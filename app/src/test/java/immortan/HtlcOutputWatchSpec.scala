package immortan

import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}

import akka.actor.{Actor, ActorRef, Props}
import fr.acinq.bitcoin.{OutPoint, Satoshi, Transaction, TxIn, TxOut}
import scodec.bits.ByteVector
import fr.acinq.eclair.blockchain.electrum.ElectrumClient
import fr.acinq.eclair.blockchain.electrum.ElectrumClient.{ScriptHashListUnspent, ScriptHashListUnspentResponse, UnspentItem}
import fr.acinq.eclair.blockchain.fee.{FeeEstimator, FeeratePerKw, FeeratesPerKw}
import fr.acinq.eclair.blockchain._
import fr.acinq.eclair.channel.Helpers.Closing
import fr.acinq.eclair.channel._
import fr.acinq.eclair.transactions.RemoteFulfill
import fr.acinq.eclair.MilliSatoshi
import fr.acinq.eclair.wire.{LightningMessage, UpdateAddHtlc, UpdateFailHtlc, UpdateFulfillHtlc}
import immortan.crypto.Tools.none
import immortan.utils.{FeeRates, FeeRatesInfo}
import org.junit.Assert.{assertEquals, assertFalse, assertTrue}
import org.junit.Test

class HtlcOutputWatchSpec {
  val unrevoked = new UnrevokedHtlcSpec
  val ourAdd: UpdateAddHtlc = unrevoked.ourAdd
  // A tx which takes our HTLC back after a timeout pays a fee which is more than this HTLC is worth at a high feerate
  val (highFeerate, lowFeerate) = (FeeratePerKw(Satoshi(500000L)), FeeratePerKw(Satoshi(2500L)))
  val highFeeEstimator: FeeEstimator = new FeeEstimator { def getFeeratePerKw(target: Int): FeeratePerKw = highFeerate }

  // A watcher of a chain and a pool of servers put what they are asked for here
  val asked = new LinkedBlockingQueue[Any]
  val bag = new MemoryChannelBag

  var stored = Option.empty[PersistentChannelData]
  var fulfilled = Vector.empty[RemoteFulfill]
  var failed = Vector.empty[UpdateAddHtlc]
  // How many times a preimage can not be stored, a database may be out of space for example
  var failingWrites = 0

  val listener: ChannelListener = new ChannelListener {
    override def addRejectedLocally(reason: LocalReject): Unit = failed :+= reason.localAdd
    override def fulfillReceived(fulfill: RemoteFulfill): Unit = if (failingWrites > 0) { failingWrites -= 1; throw new RuntimeException("A preimage is not stored") } else fulfilled :+= fulfill
  }

  def setFeerate(feerate: FeeratePerKw): Unit = {
    val feerates = FeeratesPerKw(feerate, feerate, feerate, feerate, feerate, feerate, feerate, feerate, feerate)
    LNParams.feeRates.info = FeeRatesInfo(feerates, history = Nil, stamp = 0L)
  }

  def withWatcher[T](work: => T): T = {
    val recorder: ActorRef = LNParams.system actorOf Props(new Actor { def receive: Receive = { case message => asked put message } })
    val (chainWallets0, feeRates0, blockCount0) = (LNParams.chainWallets, LNParams.feeRates, LNParams.blockCount.get)

    LNParams.chainWallets = WalletExt(wallets = Nil, catcher = null, sync = null, pool = recorder, watcher = recorder, params = null)
    LNParams.feeRates = new FeeRates(new NoDataBag)
    setFeerate(highFeerate)

    try work finally {
      LNParams.blockCount.set(blockCount0)
      LNParams.chainWallets = chainWallets0
      LNParams.feeRates = feeRates0
      LNParams.system stop recorder
    }
  }

  def makeChannel: ChannelNormal = new ChannelNormal(bag) {
    def SEND(messages: LightningMessage*): Unit = none
    def STORE(data1: PersistentChannelData): PersistentChannelData = { stored = Some(data1); data1 }
    listeners = Set(listener)
  }

  // Each message which a channel has sent to a watcher and to a pool by now
  def askedByNow: Vector[Any] = {
    unrevoked.harness.inChannel(none)
    // A message from a channel is in a mailbox of an actor at this point, a marker comes after it: a test fails if a marker does not come
    LNParams.chainWallets.watcher ! "marker"
    Stream.continually(asked.poll(10L, TimeUnit.SECONDS)).map(Option(_).get).takeWhile(_ != "marker").toVector
  }

  def confirmed(tx: Transaction, height: Int = 400000): WatchEventConfirmed = WatchEventConfirmed(BITCOIN_TX_CONFIRMED(tx), TxConfirmedAt(blockHeight = height, tx), txIndex = 0)

  def allOutgoing(chan: ChannelNormal): Set[UpdateAddHtlc] = chan.data.asInstanceOf[DATA_CLOSING].commitments.allOutgoing

  // They publish their commit tx which has our HTLC, fees are high at that time, so we have no tx which takes this HTLC back
  // This returns a channel which is closing, their commit tx, an output of our HTLC there and their tx which takes it with a preimage
  def theyPublishCommitTx: (ChannelNormal, Transaction, OutPoint, Transaction) = {
    unrevoked.weOfferAndBothSign
    val (theirCommitTx, theirSuccessTx) = unrevoked.theirTxs(unrevoked.harness.preimage1)
    val published = Closing.claimRemoteCommitTxOutputs(unrevoked.ours, unrevoked.ours.remoteCommit, theirCommitTx, highFeeEstimator)
    assertEquals(Nil, published.claimHtlcTimeoutTxs)

    val Seq(Tuple2(add, outPoint)) = Closing.outgoingHtlcOutputs(unrevoked.ours, theirCommitTx)
    assertEquals(ourAdd.amountMsat.truncateToSatoshi, theirCommitTx.txOut(outPoint.index.toInt).amount)
    assertEquals(ourAdd, add)

    val chan = makeChannel
    unrevoked.harness.inChannel(chan process DATA_CLOSING(unrevoked.ours, waitingSince = 0L, remoteCommitPublished = Some(published)))
    (chan, theirCommitTx, outPoint, theirSuccessTx)
  }

  def isWatched(messages: Seq[Any], outPoint: OutPoint): Boolean = messages.exists {
    case watch: WatchSpent => watch.txId == outPoint.txid && watch.outputIndex == outPoint.index
    case _ => false
  }

  @Test
  def outputOfOurHtlcIsWatchedWhenNoTxTakesItBack: Unit = withWatcher {
    val (_, _, outPoint, _) = theyPublishCommitTx
    // An output of our HTLC is still theirs to take with a preimage, a channel must see that: this is a proof of a payment, and a payment which we relay is fulfilled for us with it
    assertTrue(isWatched(askedByNow, outPoint))
  }

  @Test
  def closedChannelWaitsForEnoughConfirmations: Unit = withWatcher {
    val (chan, theirCommitTx, _, theirSuccessTx) = theyPublishCommitTx
    unrevoked.harness.inChannel(chan process WatchEventSpent(BITCOIN_OUTPUT_SPENT, theirSuccessTx))
    val depths = askedByNow.collect { case watch: WatchConfirmed => watch.txId -> watch.minDepth }.toMap

    // A channel fails a payment and gets removed once such a tx is confirmed, a block which may still be replaced is not enough for that
    assertTrue(Set(theirCommitTx.txid, theirSuccessTx.txid) subsetOf depths.keySet)
    assertEquals(Set(LNParams.minDepthBlocks.toLong), depths.values.toSet)
  }

  @Test
  def channelStaysWhileOutputOfOurHtlcIsNotTaken: Unit = withWatcher {
    val (chan, theirCommitTx, outPoint, theirSuccessTx) = theyPublishCommitTx
    unrevoked.harness.inChannel(chan process confirmed(theirCommitTx))
    // Nothing is left for us to take from their commit tx, but they can still take our HTLC from it
    assertEquals(Vector.empty, bag.deleted)
    assertEquals(Set(ourAdd), allOutgoing(chan))
    askedByNow

    // An app is started once again, a channel is made of what is stored
    val chan1 = makeChannel
    unrevoked.harness.inChannel(chan1 process stored.get)
    assertTrue(isWatched(askedByNow, outPoint))

    // They take our HTLC with a preimage long after that
    unrevoked.harness.inChannel(chan1 process WatchEventSpent(BITCOIN_OUTPUT_SPENT, theirSuccessTx))
    assertEquals(Vector(RemoteFulfill(ourAdd, unrevoked.harness.preimage1)), fulfilled)
    assertEquals(Vector.empty, bag.deleted)

    unrevoked.harness.inChannel(chan1 process confirmed(theirSuccessTx))
    assertEquals(Vector(ourAdd.channelId), bag.deleted)
    assertEquals(Vector.empty, failed)
  }

  @Test
  def outputOfOurHtlcIsWatchedUntilTxWhichTakesItIsConfirmed: Unit = withWatcher {
    val (chan, theirCommitTx, outPoint, theirSuccessTx) = theyPublishCommitTx
    unrevoked.harness.inChannel(chan process confirmed(theirCommitTx))
    // They take our HTLC with a preimage, a payment is fulfilled with it right away, and an app is stopped before their tx is confirmed
    unrevoked.harness.inChannel(chan process WatchEventSpent(BITCOIN_OUTPUT_SPENT, theirSuccessTx))
    assertEquals(Vector(RemoteFulfill(ourAdd, unrevoked.harness.preimage1)), fulfilled)
    assertEquals(Set.empty, allOutgoing(chan))
    askedByNow

    // A watcher of an app which is started knows nothing of what it was asked before, and a channel is done only once it sees their tx confirmed
    val chan1 = makeChannel
    unrevoked.harness.inChannel(chan1 process stored.get)
    assertTrue(isWatched(askedByNow, outPoint))

    unrevoked.harness.inChannel(chan1 process WatchEventSpent(BITCOIN_OUTPUT_SPENT, theirSuccessTx))
    assertTrue(askedByNow.exists { case watch: WatchConfirmed => watch.txId == theirSuccessTx.txid case _ => false })
    assertEquals(Vector.empty, bag.deleted)

    unrevoked.harness.inChannel(chan1 process confirmed(theirSuccessTx))
    assertEquals(Vector(ourAdd.channelId), bag.deleted)
    assertEquals(Vector.empty, failed)
  }

  @Test
  def txWhichTakesOurHtlcBackIsMadeOnceFeeGetsLower: Unit = withWatcher {
    val (chan, theirCommitTx, outPoint, _) = theyPublishCommitTx
    unrevoked.harness.inChannel(chan process confirmed(theirCommitTx))
    unrevoked.harness.inChannel(chan process CurrentBlockCount(400001L))
    assertEquals(Vector.empty, askedByNow collect { case publish: PublishAsap => publish })

    setFeerate(lowFeerate)
    unrevoked.harness.inChannel(chan process CurrentBlockCount(400002L))
    val Vector(timeoutTx) = askedByNow collect { case publish: PublishAsap => publish.tx }
    assertEquals(stored.get.asInstanceOf[DATA_CLOSING].remoteCommitPublished.get.claimHtlcTimeoutTxs, List(timeoutTx))
    assertEquals(ourAdd.cltvExpiry.underlying, timeoutTx.lockTime)
    assertEquals(outPoint, timeoutTx.txIn.head.outPoint)

    // This tx is made once and stays as it is, whatever a fee is later
    unrevoked.harness.inChannel(chan process CurrentBlockCount(400003L))
    assertEquals(Vector.empty, askedByNow collect { case publish: PublishAsap => publish })
    assertEquals(Vector.empty, bag.deleted)
    assertEquals(Vector.empty, failed)

    unrevoked.harness.inChannel(chan process confirmed(timeoutTx))
    assertEquals(Vector(ourAdd.channelId), bag.deleted)
    assertEquals(Vector(ourAdd), failed)
  }

  @Test
  def htlcIsGivenUpOnceItsOutputStaysLongAfterTimeout: Unit = withWatcher {
    val (chan, theirCommitTx, outPoint, _) = theyPublishCommitTx
    val scriptHash = ElectrumClient.computeScriptHash(theirCommitTx.txOut(outPoint.index.toInt).publicKeyScript)
    val unspent = UnspentItem(theirCommitTx.txid, outPoint.index.toInt, theirCommitTx.txOut(outPoint.index.toInt).amount.toLong, height = 400000L)
    val lastBlock = ourAdd.cltvExpiry.underlying + LNParams.blocksPerDay
    assertEquals(outPoint, unspent.outPoint)

    unrevoked.harness.inChannel(chan process confirmed(theirCommitTx))
    // A timeout of our HTLC was not that long ago, a server is not asked yet
    LNParams.blockCount.set(lastBlock)
    unrevoked.harness.inChannel(chan process CurrentBlockCount(lastBlock))
    assertEquals(Vector.empty, askedByNow collect { case request: ScriptHashListUnspent => request })
    // Nothing is given up before that, whatever a server tells
    unrevoked.harness.inChannel(chan process ScriptHashListUnspentResponse(scriptHash, unspent :: Nil))
    assertEquals(Set(ourAdd), allOutgoing(chan))

    LNParams.blockCount.set(lastBlock + 1L)
    unrevoked.harness.inChannel(chan process CurrentBlockCount(lastBlock + 1L))
    assertEquals(Vector(ScriptHashListUnspent(scriptHash)), askedByNow collect { case request: ScriptHashListUnspent => request })

    // A server tells that an output is not there any more: a tx which takes it is on its way to us
    unrevoked.harness.inChannel(chan process ScriptHashListUnspentResponse(scriptHash, Nil))
    assertEquals(Set(ourAdd), allOutgoing(chan))
    assertEquals(Vector.empty, bag.deleted)
    assertEquals(Vector.empty, failed)

    // A server tells that an output is still there
    unrevoked.harness.inChannel(chan process ScriptHashListUnspentResponse(scriptHash, unspent :: Nil))
    assertEquals(Vector(ourAdd.channelId), bag.deleted)
    assertEquals(Set.empty, allOutgoing(chan))
    assertEquals(Vector(ourAdd), failed)
  }

  @Test
  def txIsWatchedOnlyOncePreimageIsStored: Unit = withWatcher {
    val (chan, theirCommitTx, _, theirSuccessTx) = theyPublishCommitTx
    unrevoked.harness.inChannel(chan process confirmed(theirCommitTx))
    askedByNow

    // A preimage can not be stored: a channel must not get to know that their tx is confirmed, it would be removed with no preimage left
    failingWrites = 1
    unrevoked.harness.inChannel(chan process WatchEventSpent(BITCOIN_OUTPUT_SPENT, theirSuccessTx))
    assertEquals(Vector.empty, askedByNow collect { case watch: WatchConfirmed => watch.txId })
    assertEquals(Set(ourAdd), allOutgoing(chan))
    assertEquals(Vector.empty, fulfilled)

    // A watcher tells about their tx once again when it gets into a block
    unrevoked.harness.inChannel(chan process WatchEventSpent(BITCOIN_OUTPUT_SPENT, theirSuccessTx))
    assertEquals(Vector(theirSuccessTx.txid), askedByNow collect { case watch: WatchConfirmed => watch.txId })
    assertEquals(Vector(RemoteFulfill(ourAdd, unrevoked.harness.preimage1)), fulfilled)
  }

  // One more part of the same payment, it has the same payment hash
  val ourOtherAdd: UpdateAddHtlc = unrevoked.harness.fixture.add(1L, MilliSatoshi(60000000L), unrevoked.harness.preimage1)

  // This returns their commit tx
  def weOfferTwoPartsAndBothSign: Transaction = {
    unrevoked.weOffer(ourAdd)
    unrevoked.weOffer(ourOtherAdd)
    unrevoked.weSignAndTheyRevoke
    unrevoked.theySignAndWeRevoke
    unrevoked.theirs.localCommit.publishableTxs.commitTx.tx
  }

  // Their commit tx has two parts of one payment of ours, no tx of ours takes them back since fees are high
  // This returns a channel which is closing, their commit tx, and for each of our HTLCs its output and their tx which takes it with a preimage
  def theyPublishCommitTxWithTwoParts: (ChannelNormal, Transaction, Map[UpdateAddHtlc, (OutPoint, Transaction)]) = {
    val theirCommitTx = weOfferTwoPartsAndBothSign
    val fulfill = UpdateFulfillHtlc(ourAdd.channelId, ourAdd.id, unrevoked.harness.preimage1)
    val successTxs = Closing.claimCurrentLocalCommitTxOutputs(unrevoked.theirs.addLocalProposal(fulfill), theirCommitTx, unrevoked.harness.feeConf).htlcSuccessTxs
    val published = Closing.claimRemoteCommitTxOutputs(unrevoked.ours, unrevoked.ours.remoteCommit, theirCommitTx, highFeeEstimator)
    assertEquals(Nil, published.claimHtlcTimeoutTxs)
    assertEquals(2, successTxs.size)

    val chan = makeChannel
    unrevoked.harness.inChannel(chan process DATA_CLOSING(unrevoked.ours, waitingSince = 0L, remoteCommitPublished = Some(published)))
    val outputs = for ((add, outPoint) <- Closing.outgoingHtlcOutputs(unrevoked.ours, theirCommitTx)) yield add -> (outPoint, successTxs.find(_.txIn.head.outPoint == outPoint).get)
    (chan, theirCommitTx, outputs.toMap)
  }

  @Test
  def outputOfOtherPartIsTakenBackWhenPeerTakesOnePart: Unit = withWatcher {
    val (chan, theirCommitTx, outputs) = theyPublishCommitTxWithTwoParts
    val (Tuple2(_, theirSuccessTx), Tuple2(otherOutPoint, _)) = (outputs(ourAdd), outputs(ourOtherAdd))
    unrevoked.harness.inChannel(chan process confirmed(theirCommitTx))

    // They take one part with a preimage: a payment is done, and an output of another part is still there
    unrevoked.harness.inChannel(chan process WatchEventSpent(BITCOIN_OUTPUT_SPENT, theirSuccessTx))
    assertEquals(Set(ourAdd, ourOtherAdd), fulfilled.map(_.ourAdd).toSet)
    unrevoked.harness.inChannel(chan process confirmed(theirSuccessTx))
    assertEquals(Vector.empty, bag.deleted)
    askedByNow

    // A tx which takes another part back is made once it is worth its fee, a channel is done when that output is taken
    setFeerate(lowFeerate)
    unrevoked.harness.inChannel(chan process CurrentBlockCount(400002L))
    val Vector(timeoutTx) = askedByNow collect { case publish: PublishAsap => publish.tx }
    assertEquals(otherOutPoint, timeoutTx.txIn.head.outPoint)
    assertEquals(Vector.empty, bag.deleted)

    unrevoked.harness.inChannel(chan process confirmed(timeoutTx))
    assertEquals(Vector(ourAdd.channelId), bag.deleted)
    // A payment is not failed after its preimage is known
    assertEquals(Vector.empty, failed)
  }

  @Test
  def channelIsDoneOnceOutputOfResolvedHtlcStaysLongAfterTimeout: Unit = withWatcher {
    val (chan, theirCommitTx, _, theirSuccessTx) = theyPublishCommitTx
    val lastBlock = ourAdd.cltvExpiry.underlying + LNParams.blocksPerDay
    unrevoked.harness.inChannel(chan process confirmed(theirCommitTx))

    // Their tx with a preimage is seen and never gets into a block: a payment is done, and its output stays where it is
    unrevoked.harness.inChannel(chan process WatchEventSpent(BITCOIN_OUTPUT_SPENT, theirSuccessTx))
    assertEquals(Vector(RemoteFulfill(ourAdd, unrevoked.harness.preimage1)), fulfilled)
    askedByNow

    LNParams.blockCount.set(lastBlock)
    unrevoked.harness.inChannel(chan process CurrentBlockCount(lastBlock))
    assertEquals(Vector.empty, bag.deleted)

    // It is given up by time alone, a server is not asked about an output whose payment is resolved
    LNParams.blockCount.set(lastBlock + 1L)
    unrevoked.harness.inChannel(chan process CurrentBlockCount(lastBlock + 1L))
    assertEquals(Vector.empty, askedByNow collect { case request: ScriptHashListUnspent => request })
    assertEquals(Vector(ourAdd.channelId), bag.deleted)
    assertEquals(Vector.empty, failed)
  }

  @Test
  def confirmedTimeoutTxIsMatchedToHtlcByItsOutput: Unit = {
    val theirCommitTx = weOfferTwoPartsAndBothSign
    // Only a larger part is worth a fee of a tx which takes it back at this feerate
    val midFeeEstimator: FeeEstimator = new FeeEstimator { def getFeeratePerKw(target: Int): FeeratePerKw = FeeratePerKw(Satoshi(100000L)) }
    val published = Closing.claimRemoteCommitTxOutputs(unrevoked.ours, unrevoked.ours.remoteCommit, theirCommitTx, midFeeEstimator)
    val outputs = Closing.outgoingHtlcOutputs(unrevoked.ours, theirCommitTx).toMap
    val List(timeoutTx) = published.claimHtlcTimeoutTxs

    assertEquals(ourAdd.cltvExpiry, ourOtherAdd.cltvExpiry)
    assertEquals(outputs(ourOtherAdd), timeoutTx.txIn.head.outPoint)
    // A smaller part is not failed when a tx which takes a larger part back is confirmed: a peer can still take it with a preimage
    assertEquals((Set(ourOtherAdd), false), Closing.timedoutHtlcs(unrevoked.ours, unrevoked.ours.remoteCommit, published, timeoutTx))
  }

  @Test
  def timeoutTxWhichWasMadeStaysWhenClaimsAreMadeAgain: Unit = {
    unrevoked.weOfferAndBothSign
    val (theirCommitTx, _) = unrevoked.theirTxs(unrevoked.harness.preimage1)
    val Seq(Tuple2(_, outPoint)) = Closing.outgoingHtlcOutputs(unrevoked.ours, theirCommitTx)
    val published = Closing.claimRemoteCommitTxOutputs(unrevoked.ours, unrevoked.ours.remoteCommit, theirCommitTx, unrevoked.harness.fixture.feeEstimator)
    val recomputed = Closing.claimRemoteCommitTxOutputs(unrevoked.ours, unrevoked.ours.remoteCommit, theirCommitTx, unrevoked.harness.fixture.higherFeeEstimator)
    val (List(timeoutTx), List(otherTimeoutTx)) = (published.claimHtlcTimeoutTxs, recomputed.claimHtlcTimeoutTxs)
    assertEquals(List(outPoint, outPoint), List(timeoutTx, otherTimeoutTx).map(_.txIn.head.outPoint))
    assertTrue(timeoutTx.txid != otherTimeoutTx.txid)

    // The first one may be in a chain already, and it is what a channel waits for
    assertEquals(List(timeoutTx), Closing.withNewHtlcClaims(published, recomputed).claimHtlcTimeoutTxs)
    // A fee of a tx of ours is counted even if that tx is not the one which is stored: a wallet may have been restored after it was sent
    val closing = DATA_CLOSING(unrevoked.ours, waitingSince = 0L, remoteCommitPublished = Some(published))
    val fee = theirCommitTx.txOut(outPoint.index.toInt).amount - otherTimeoutTx.txOut.map(_.amount).sum
    assertEquals(Some(fee), Helpers.chainFeePaid(otherTimeoutTx, closing))
    assertEquals(None, Helpers.chainFeePaid(takenBack(outPoint), closing))
    // A tx is added for an output which had none
    assertEquals(List(otherTimeoutTx), Closing.withNewHtlcClaims(published.copy(claimHtlcTimeoutTxs = Nil), recomputed).claimHtlcTimeoutTxs)
  }

  // They offer an HTLC and both sides sign it, its preimage is not known to us yet
  def theyOfferAndBothSign: UpdateAddHtlc = {
    val theirAdd = unrevoked.harness.fixture.add(0L, MilliSatoshi(70000000L), unrevoked.harness.preimage2)
    unrevoked.theirs = unrevoked.theirs.addLocalProposal(theirAdd).copy(localNextHtlcId = unrevoked.theirs.localNextHtlcId + 1)
    unrevoked.ours = unrevoked.ours.receiveAdd(theirAdd)
    unrevoked.theySignAndWeRevoke
    unrevoked.weSignAndTheyRevoke
    theirAdd
  }

  @Test
  def confirmedTxsOfOurCommitTxStayWhenPreimageComesLate: Unit = withWatcher {
    // They offer an HTLC and both sides sign it, then we publish our commit tx: a preimage is not known yet
    val theirAdd = theyOfferAndBothSign

    val ourCommitTx = unrevoked.ours.localCommit.publishableTxs.commitTx.tx
    val published = Closing.claimCurrentLocalCommitTxOutputs(unrevoked.ours, ourCommitTx, unrevoked.harness.feeConf)
    val Some(mainTx) = published.claimMainDelayedOutputTx
    assertEquals(Nil, published.htlcSuccessTxs)
    LNParams.blockCount.set(400000L)

    val chan = makeChannel
    unrevoked.harness.inChannel(chan process DATA_CLOSING(unrevoked.ours, waitingSince = 0L, localCommitPublished = Some(published)))
    unrevoked.harness.inChannel(chan process confirmed(ourCommitTx))
    unrevoked.harness.inChannel(chan process confirmed(mainTx))

    assertEquals(Vector.empty, bag.deleted)

    // A preimage comes when both txs are deep in a chain, and a feerate is not what it was
    setFeerate(FeeratePerKw(Satoshi(5000L)))
    unrevoked.harness.inChannel(chan process CMD_FULFILL_HTLC(unrevoked.harness.preimage2, theirAdd))
    val Some(published1) = chan.data.asInstanceOf[DATA_CLOSING].localCommitPublished
    assertEquals(1, published1.htlcSuccessTxs.size)
    assertEquals(1, published1.claimHtlcDelayedTxs.size)

    // A tx which has taken our main output is the same, and what is confirmed is still known: a channel would wait for another tx forever otherwise
    assertEquals(Some(mainTx), published1.claimMainDelayedOutputTx)
    assertTrue(published1.isCommitConfirmed)
    assertTrue(published1.isIrrevocablySpent(mainTx))
  }

  // A tx of a peer which takes an output back after a timeout
  def takenBack(outPoint: OutPoint): Transaction = Transaction(version = 2, TxIn(outPoint, ByteVector.empty, 0L) :: Nil, TxOut(Satoshi(60000L), ByteVector.empty) :: Nil, lockTime = 500000L)
  val takenBackAt = 500001

  @Test
  def channelStaysWhilePreimageOfIncomingHtlcMayCome: Unit = withWatcher {
    // We relay a payment and publish our commit tx, a next node has not fulfilled that payment yet
    val theirAdd = theyOfferAndBothSign
    val ourCommitTx = unrevoked.ours.localCommit.publishableTxs.commitTx.tx
    val published = Closing.claimCurrentLocalCommitTxOutputs(unrevoked.ours, ourCommitTx, unrevoked.harness.feeConf)
    val Seq(Tuple2(add, outPoint)) = Closing.incomingHtlcOutputs(unrevoked.ours.localCommit)
    assertEquals(theirAdd, add)
    val Some(mainTx) = published.claimMainDelayedOutputTx
    LNParams.blockCount.set(400000L)

    val chan = makeChannel
    unrevoked.harness.inChannel(chan process DATA_CLOSING(unrevoked.ours, waitingSince = 0L, localCommitPublished = Some(published)))
    assertTrue(isWatched(askedByNow, outPoint))
    unrevoked.harness.inChannel(chan process confirmed(ourCommitTx))
    unrevoked.harness.inChannel(chan process confirmed(mainTx))
    // Nothing is left for a tx of ours to take, but an output of their HTLC is there: we take it once a preimage comes
    assertEquals(Vector.empty, bag.deleted)

    // An app is started once again, and a preimage comes after that
    val chan1 = makeChannel
    setFeerate(lowFeerate)
    unrevoked.harness.inChannel(chan1 process stored.get)
    assertTrue(isWatched(askedByNow, outPoint))
    unrevoked.harness.inChannel(chan1 process CMD_FULFILL_HTLC(unrevoked.harness.preimage2, theirAdd))
    val Some(published1) = chan1.data.asInstanceOf[DATA_CLOSING].localCommitPublished
    val (List(successTx), List(delayedTx)) = (published1.htlcSuccessTxs, published1.claimHtlcDelayedTxs)
    assertTrue(askedByNow.collect { case publish: PublishAsap => publish.tx } contains successTx)
    assertEquals(outPoint, successTx.txIn.head.outPoint)

    unrevoked.harness.inChannel(chan1 process confirmed(successTx))
    assertEquals(Vector.empty, bag.deleted)
    unrevoked.harness.inChannel(chan1 process confirmed(delayedTx))
    assertEquals(Vector(theirAdd.channelId), bag.deleted)
  }

  @Test
  def channelIsDoneOncePeerTakesIncomingHtlcBack: Unit = withWatcher {
    // A commit tx of a peer has an HTLC which that peer has sent to us, we have no preimage and so no tx of ours takes its output
    val theirAdd = theyOfferAndBothSign
    val theirCommitTx = unrevoked.theirs.localCommit.publishableTxs.commitTx.tx
    val published = Closing.claimRemoteCommitTxOutputs(unrevoked.ours, unrevoked.ours.remoteCommit, theirCommitTx, unrevoked.harness.fixture.feeEstimator)
    val Seq(Tuple2(add, outPoint)) = Closing.incomingHtlcOutputs(unrevoked.ours, theirCommitTx)
    assertEquals(theirAdd.amountMsat.truncateToSatoshi, theirCommitTx.txOut(outPoint.index.toInt).amount)
    assertEquals(Nil, published.claimHtlcSuccessTxs)
    assertEquals(theirAdd, add)
    LNParams.blockCount.set(400000L)

    val chan = makeChannel
    unrevoked.harness.inChannel(chan process DATA_CLOSING(unrevoked.ours, waitingSince = 0L, remoteCommitPublished = Some(published)))
    assertTrue(isWatched(askedByNow, outPoint))
    unrevoked.harness.inChannel(chan process confirmed(theirCommitTx))
    for (tx <- published.claimMainOutputTx) unrevoked.harness.inChannel(chan process confirmed(tx))
    assertEquals(Vector.empty, bag.deleted)

    // A peer takes its HTLC back after a timeout: a preimage is of no use after that
    val theirTimeoutTx = takenBack(outPoint)
    unrevoked.harness.inChannel(chan process WatchEventSpent(BITCOIN_OUTPUT_SPENT, theirTimeoutTx))
    assertTrue(askedByNow.exists { case watch: WatchConfirmed => watch.txId == theirTimeoutTx.txid case _ => false })
    LNParams.blockCount.set(takenBackAt)
    unrevoked.harness.inChannel(chan process confirmed(theirTimeoutTx, takenBackAt))
    assertEquals(Vector(theirAdd.channelId), bag.deleted)
    // A peer has paid a fee of that tx, it is not counted as ours
    assertFalse(bag.feeIds contains theirTimeoutTx.txid.toHex)
  }

  @Test
  def partOfIncomingPaymentCountsOnlyWhileClosedChannelCanTakeIt: Unit = withWatcher {
    val theirAdd = theyOfferAndBothSign
    val theirCommitTx = unrevoked.theirs.localCommit.publishableTxs.commitTx.tx
    val published = Closing.claimRemoteCommitTxOutputs(unrevoked.ours, unrevoked.ours.remoteCommit, theirCommitTx, unrevoked.harness.fixture.feeEstimator)
    val Seq(Tuple2(_, outPoint)) = Closing.incomingHtlcOutputs(unrevoked.ours, theirCommitTx)
    LNParams.blockCount.set(400000L)

    // Their commit tx has an output of a part of an incoming payment, so it counts until a peer takes that output back
    // Our commit tx is published too and has such an output, but it will never be in a chain once their commit tx is confirmed
    val ourCommitTx = unrevoked.ours.localCommit.publishableTxs.commitTx.tx
    val ourPublished = Closing.claimCurrentLocalCommitTxOutputs(unrevoked.ours, ourCommitTx, unrevoked.harness.feeConf)
    val chan = makeChannel
    unrevoked.harness.inChannel(chan process DATA_CLOSING(unrevoked.ours, waitingSince = 0L, localCommitPublished = Some(ourPublished), remoteCommitPublished = Some(published)))
    assertEquals(Set(theirAdd), Set(theirAdd).filter(ChannelMaster.canCollect(_)(chan)))
    unrevoked.harness.inChannel(chan process confirmed(theirCommitTx))
    assertEquals(Set(theirAdd), Set(theirAdd).filter(ChannelMaster.canCollect(_)(chan)))
    unrevoked.harness.inChannel(chan process confirmed(takenBack(outPoint), takenBackAt))
    assertEquals(Set(theirAdd), chan.data.asInstanceOf[DATA_CLOSING].commitments.crossSignedIncoming.map(_.theirAdd))
    assertEquals(Set.empty, Set(theirAdd).filter(ChannelMaster.canCollect(_)(chan)))
  }

  @Test
  def partWhichPublishedCommitTxDoesNotHaveIsNotCounted: Unit = withWatcher {
    // We fail a part of an incoming payment and sign that, a peer does not revoke its previous commit tx and publishes a next one which has no such HTLC
    val theirAdd = theyOfferAndBothSign
    val fail = UpdateFailHtlc(theirAdd.channelId, theirAdd.id, ByteVector.fill(292)(0))
    unrevoked.ours = unrevoked.ours.addLocalProposal(fail)
    unrevoked.theirs = unrevoked.theirs.receiveFail(fail)
    unrevoked.weSign

    val Left(waiting) = unrevoked.ours.remoteNextCommitInfo
    val theirNextCommitTx = unrevoked.theirs.localCommit.publishableTxs.commitTx.tx
    val published = Closing.claimRemoteCommitTxOutputs(unrevoked.ours, waiting.nextRemoteCommit, theirNextCommitTx, unrevoked.harness.fixture.feeEstimator)
    assertEquals(Nil, Closing.incomingHtlcOutputs(unrevoked.ours, theirNextCommitTx))

    // A state of a channel still has that part, but a preimage would get nothing for it: a payment is not to be taken as paid by a sum with it
    val chan = makeChannel
    unrevoked.harness.inChannel(chan process DATA_CLOSING(unrevoked.ours, waitingSince = 0L, nextRemoteCommitPublished = Some(published)))
    assertEquals(Set(theirAdd), unrevoked.ours.crossSignedIncoming.map(_.theirAdd))
    assertEquals(Set.empty, Set(theirAdd).filter(ChannelMaster.canCollect(_)(chan)))
  }

  @Test
  def channelIsDoneOnceItIsTooLateForPreimage: Unit = withWatcher {
    val theirAdd = theyOfferAndBothSign
    val theirCommitTx = unrevoked.theirs.localCommit.publishableTxs.commitTx.tx
    val published = Closing.claimRemoteCommitTxOutputs(unrevoked.ours, unrevoked.ours.remoteCommit, theirCommitTx, unrevoked.harness.fixture.feeEstimator)
    val lastBlock = theirAdd.cltvExpiry.underlying + Closing.fulfillWaitBlocks
    LNParams.blockCount.set(400000L)

    val chan = makeChannel
    unrevoked.harness.inChannel(chan process DATA_CLOSING(unrevoked.ours, waitingSince = 0L, remoteCommitPublished = Some(published)))
    unrevoked.harness.inChannel(chan process confirmed(theirCommitTx))
    for (tx <- published.claimMainOutputTx) unrevoked.harness.inChannel(chan process confirmed(tx))
    unrevoked.harness.inChannel(chan process CurrentBlockCount(lastBlock))
    assertEquals(Vector.empty, bag.deleted)

    // Nobody takes that output, a channel does not wait for it forever, and it is removed once
    unrevoked.harness.inChannel(chan process CurrentBlockCount(lastBlock + 1L))
    unrevoked.harness.inChannel(chan process CurrentBlockCount(lastBlock + 2L))
    assertEquals(Vector(theirAdd.channelId), bag.deleted)
  }

  @Test
  def channelIsRemovedAgainIfThatFailsOrIfItIsStoredAfterThat: Unit = withWatcher {
    val theirAdd = theyOfferAndBothSign
    val theirCommitTx = unrevoked.theirs.localCommit.publishableTxs.commitTx.tx
    val published = Closing.claimRemoteCommitTxOutputs(unrevoked.ours, unrevoked.ours.remoteCommit, theirCommitTx, unrevoked.harness.fixture.feeEstimator)
    val lastBlock = theirAdd.cltvExpiry.underlying + Closing.fulfillWaitBlocks
    LNParams.blockCount.set(400000L)

    val chan = makeChannel
    unrevoked.harness.inChannel(chan process DATA_CLOSING(unrevoked.ours, waitingSince = 0L, remoteCommitPublished = Some(published)))
    unrevoked.harness.inChannel(chan process confirmed(theirCommitTx))
    for (tx <- published.claimMainOutputTx) unrevoked.harness.inChannel(chan process confirmed(tx))

    // A database fails when a channel is to be removed, so it is tried on a next block
    bag.failingDeletes = 1
    unrevoked.harness.inChannel(chan process CurrentBlockCount(lastBlock + 1L))
    assertEquals(Vector.empty, bag.deleted)
    unrevoked.harness.inChannel(chan process CurrentBlockCount(lastBlock + 2L))
    unrevoked.harness.inChannel(chan process CurrentBlockCount(lastBlock + 3L))
    assertEquals(Vector(theirAdd.channelId), bag.deleted)

    // A peer tells its new address, and a channel which is still in memory is stored with it: it is removed once again
    unrevoked.harness.inChannel(chan process unrevoked.ours.remoteInfo)
    assertEquals(Some(chan.data), stored)
    unrevoked.harness.inChannel(chan process CurrentBlockCount(lastBlock + 4L))
    unrevoked.harness.inChannel(chan process CurrentBlockCount(lastBlock + 5L))
    assertEquals(Vector(theirAdd.channelId, theirAdd.channelId), bag.deleted)
  }
}
