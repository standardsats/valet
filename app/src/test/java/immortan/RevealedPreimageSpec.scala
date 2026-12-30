package immortan

import fr.acinq.bitcoin.DeterministicWallet._
import fr.acinq.bitcoin._
import fr.acinq.eclair._
import fr.acinq.eclair.blockchain.CurrentBlockCount
import fr.acinq.eclair.blockchain.fee.{FeeTargets, FeeratePerKw, OnChainFeeConf}
import fr.acinq.eclair.channel.Helpers.{Closing, Funding}
import fr.acinq.eclair.channel._
import fr.acinq.eclair.crypto.ShaChain
import fr.acinq.eclair.transactions.Transactions.InputInfo
import fr.acinq.eclair.transactions.{CommitmentSpec, DirectedHtlc, LocalFulfill}
import fr.acinq.eclair.wire._
import immortan.Channel.{OPEN, SLEEPING}
import immortan.crypto.Tools.none
import immortan.sqlite.{ChannelTxFeesSummary, DBInterface, PreparedQuery, RichCursor}
import org.junit.Assert.{assertEquals, assertTrue}
import org.junit.Test
import scodec.bits.ByteVector

import scala.concurrent.duration._
import scala.concurrent.{Await, Future}
import scala.util.Try

// Keeps rows of an HTLC info table in memory, each row has an id which it is stored under and a number of a commit tx
class MemoryChannelBag extends ChannelBag {
  var htlcInfoRows = Vector.empty[(Long, Long, ChannelBag.Hash160AndCltv)]
  var deleted = Vector.empty[ByteVector32]
  var feeIds = Vector.empty[String]
  // How many times a channel can not be removed
  var failingDeletes = 0

  val db: DBInterface = new DBInterface {
    def txWrap[T](run: => T): T = run
    def change(sql: String, params: Object*): Unit = none
    def change(prepared: PreparedQuery, params: Object*): Unit = none
    def select(sql: String, params: String*): RichCursor = null
    def select(prepared: PreparedQuery, params: String*): RichCursor = null
    def makePreparedQuery(sql: String): PreparedQuery = null
  }

  def all: Iterable[PersistentChannelData] = Nil
  def put(data: PersistentChannelData): PersistentChannelData = data
  def delete(channelId: ByteVector32): Unit = synchronized { if (failingDeletes > 0) { failingDeletes -= 1; throw new RuntimeException("A channel is not removed") } else deleted :+= channelId }

  def htlcInfos(commitNumer: Long): Iterable[ChannelBag.Hash160AndCltv] = synchronized(htlcInfoRows).collect { case (_, number, info) if number == commitNumer => info }
  def putHtlcInfo(sid: Long, commitNumber: Long, paymentHash: ByteVector32, cltvExpiry: CltvExpiry): Unit = synchronized(htlcInfoRows :+= (sid, commitNumber, ChannelBag.Hash160AndCltv(Crypto.ripemd160(paymentHash), cltvExpiry)))
  def putHtlcInfos(htlcs: Seq[DirectedHtlc], sid: Long, commitNumber: Long): Unit = for (htlc <- htlcs) putHtlcInfo(sid, commitNumber, htlc.add.paymentHash, htlc.add.cltvExpiry)
  def rmHtlcInfos(sid: Long): Unit = synchronized(htlcInfoRows = htlcInfoRows.filterNot(_._1 == sid))

  def channelTxFeesSummary: Try[ChannelTxFeesSummary] = Try(ChannelTxFeesSummary(Satoshi(0L), 0L))
  def addChannelTxFee(feePaid: Satoshi, idenitifer: String, tag: String): Unit = synchronized(feeIds :+= idenitifer)
}

class RevealedPreimageSpec {
  val fixture = new RemoteCommitClaimSpec
  val features: ChannelFeatures = ChannelFeatures.fromChannelType(ChannelTypes.StaticRemoteKeyOnly)
  val feeConf: OnChainFeeConf = OnChainFeeConf(FeeTargets(fundingBlockTarget = 6, commitmentBlockTarget = 6, mutualCloseBlockTarget = 6, claimMainBlockTarget = 6), fixture.feeEstimator)
  val (preimage1, preimage2) = (ByteVector32(ByteVector.fill(32)(1)), ByteVector32(ByteVector.fill(32)(2)))

  // Each side has its own keys here, so a signature which one side makes is checked by another side
  def paramsOf(seed: Int, isFunder: Boolean): LocalParams = fixture.localParams.copy(keys = ChannelKeys.fromPath(generate(ByteVector.fill(32)(seed.toByte)), KeyPath("m/1'/2'")), isFunder = isFunder, walletStaticPaymentBasepoint = fixture.key(10 + seed).publicKey)

  def asRemote(params: LocalParams): RemoteParams = RemoteParams(params.dustLimit, params.maxHtlcValueInFlightMsat, params.channelReserve, params.htlcMinimum, params.toSelfDelay, params.maxAcceptedHtlcs,
    params.keys.fundingKey.publicKey, params.keys.revocationKey.publicKey, params.walletStaticPaymentBasepoint, params.keys.delayedPaymentKey.publicKey, params.keys.htlcKey.publicKey)

  val (ourParams, theirParams) = (paramsOf(seed = 1, isFunder = false), paramsOf(seed = 2, isFunder = true))
  val commitInput: InputInfo = Funding.makeFundingInputInfo(ByteVector32.One, 0, Satoshi(1000000L), ourParams.keys.fundingKey.publicKey, theirParams.keys.fundingKey.publicKey)

  def commitsOf(local: LocalParams, remote: LocalParams, localBalance: MilliSatoshi, remoteBalance: MilliSatoshi): NormalCommits = {
    val (localSpec, remoteSpec) = (CommitmentSpec(FeeratePerKw(Satoshi(2500L)), localBalance, remoteBalance), CommitmentSpec(FeeratePerKw(Satoshi(2500L)), remoteBalance, localBalance))
    val localCommitTx = NormalCommits.makeLocalTxs(features, 0L, local, asRemote(remote), commitInput, local.keys.commitmentPoint(0L), localSpec)._1
    val remoteCommitTx = NormalCommits.makeRemoteTxs(features, 0L, local, asRemote(remote), commitInput, remote.keys.commitmentPoint(0L), remoteSpec)._1

    NormalCommits(channelFlags = 0, fixture.channelId, features, remoteNextCommitInfo = Right(remote.keys.commitmentPoint(1L)), ShaChain.init, updateOpt = None, postCloseOutgoingResolvedIds = Set.empty,
      RemoteNodeInfo(fixture.key(40).publicKey, NodeAddress.unresolved(9735, 127, 0, 0, 1), "peer"), local, asRemote(remote), LocalCommit(0L, localSpec, PublishableTxs(localCommitTx, Nil)),
      RemoteCommit(0L, remoteSpec, remoteCommitTx.tx.txid, remote.keys.commitmentPoint(0L)), LocalChanges(proposed = Nil, signed = Nil), RemoteChanges(proposed = Nil, acked = Nil), localNextHtlcId = 0L, remoteNextHtlcId = 0L, commitInput)
  }

  var sent = Vector.empty[LightningMessage]
  var errors = Vector.empty[Throwable]
  var stored = Option.empty[PersistentChannelData]
  // Preimages of payments which are complete, a payment FSM reveals these
  var revealed = Set.empty[ByteVector32]

  val listener: ChannelListener = new ChannelListener {
    override def onException: PartialFunction[ChannelListener.Malfunction, Unit] = { case (error, _, _) => errors :+= error }

    // This is what ChannelMaster does once HTLCs get cross-signed: a preimage of a complete payment is revealed, then a channel is asked to sign
    override def notifyResolvers: Unit = {
      for (UpdateAddHtlcExt(theirAdd, _) <- ourCommits.crossSignedIncoming; preimage <- revealed if theirAdd.paymentHash == Crypto.sha256(preimage)) chan process CMD_FULFILL_HTLC(preimage, theirAdd)
      chan process CMD_SIGN
    }
  }

  val bag = new MemoryChannelBag

  def makeChannel: ChannelNormal = new ChannelNormal(bag) {
    def SEND(messages: LightningMessage*): Unit = sent ++= messages
    def STORE(data1: PersistentChannelData): PersistentChannelData = { stored = Some(data1); data1 }
    listeners = Set(listener)
  }

  var chan: ChannelNormal = makeChannel

  def ourCommits: NormalCommits = chan.data.asInstanceOf[DATA_NORMAL].commitments

  // A channel has one thread for all its work, and its work makes more work for it: all of that is done when this returns
  def inChannel[T](work: => T): T = {
    val result = Await.result(Future(work)(Channel.channelContext), 10.seconds)
    for (_ <- 1 to 10) Await.result(Future(none)(Channel.channelContext), 10.seconds)
    result
  }

  // Messages of one flight are in a queue of a channel before it starts to work on the first of them, this returns what a channel sends back
  def weGet(messages: Any*): Vector[LightningMessage] = {
    inChannel { sent = Vector.empty; messages foreach chan.process }
    inChannel(sent)
  }

  // Their side is not a channel here: it is free to send its messages in any order and to be silent
  var theirs: NormalCommits = commitsOf(theirParams, ourParams, localBalance = MilliSatoshi(600000000L), remoteBalance = MilliSatoshi(400000000L))

  def theyOffer(add: UpdateAddHtlc): UpdateAddHtlc = {
    theirs = theirs.addLocalProposal(add).copy(localNextHtlcId = theirs.localNextHtlcId + 1)
    add
  }

  def theySign: CommitSig = {
    val (theirs1, commitSig, _) = theirs.sendCommit
    theirs = theirs1
    commitSig
  }

  // They check our signatures here, this returns revocations which they owe to us after that
  def theyGet(messages: Seq[LightningMessage]): Seq[RevokeAndAck] = messages.flatMap {
    case revocation: RevokeAndAck => theirs = theirs.receiveRevocation(revocation); None
    case fulfill: UpdateFulfillHtlc => theirs = theirs.receiveFulfill(fulfill)._1; None
    case commitSig: CommitSig => val (theirs1, revocation) = theirs.receiveCommit(commitSig); theirs = theirs1; Some(revocation)
    case _ => None
  }

  // A side which follows the protocol forgets updates which were not signed before a disconnect, its own updates too
  def theyReconnect: ChannelReestablish = {
    val theirUnsignedAdds = theirs.localChanges.proposed.collect { case add: UpdateAddHtlc => add }
    theirs = theirs.copy(localChanges = theirs.localChanges.copy(proposed = Nil), remoteChanges = theirs.remoteChanges.copy(proposed = Nil), localNextHtlcId = theirs.localNextHtlcId - theirUnsignedAdds.size)
    ChannelReestablish(fixture.channelId, theirs.localCommit.index + 1, theirs.remoteCommit.index, ourParams.keys.commitmentSecret(theirs.remoteCommit.index - 1), theirParams.keys.commitmentPoint(theirs.localCommit.index))
  }

  def start: Unit = inChannel {
    val ours = commitsOf(ourParams, theirParams, localBalance = MilliSatoshi(400000000L), remoteBalance = MilliSatoshi(600000000L))
    chan.become(DATA_NORMAL(ours, shortChannelId = 1L), OPEN)
  }

  // An app is stopped with no notice and is started again: a new channel gets what was stored last
  def restart: Unit = inChannel {
    chan = makeChannel
    chan process stored.get
  }

  // We know a preimage of their HTLC, they know it too, and they do not sign its removal: this HTLC must be taken on chain before it expires
  def assertHtlcIsSafe(theirAdd: UpdateAddHtlc, preimage: ByteVector32, theirCommit: RemoteCommit): Unit = {
    assertEquals(SLEEPING, inChannel(chan.state))
    assertEquals(Set(LocalFulfill(theirAdd, preimage)), inChannel(ourCommits.revealedFulfills))

    val ourCommitTx = ourCommits.localCommit.publishableTxs.commitTx.tx
    val theirCommitTx = theirs.localCommit.publishableTxs.commitTx.tx
    assertEquals(theirCommit.txid, theirCommitTx.txid)

    // Whichever commit tx gets into a chain, we have a tx which takes this HTLC with a preimage
    assertEquals(1, Closing.claimCurrentLocalCommitTxOutputs(ourCommits, ourCommitTx, feeConf).htlcSuccessTxs.size)
    assertEquals(1, Closing.claimRemoteCommitTxOutputs(ourCommits, theirCommit, theirCommitTx, fixture.feeEstimator).claimHtlcSuccessTxs.size)

    // A channel is closed while there is still time to do that: a peer can take this HTLC back once it expires
    weGet(CurrentBlockCount(theirAdd.cltvExpiry.underlying - LNParams.ncFulfillSafetyBlocks))
    assertEquals(Vector.empty, inChannel(errors))
    weGet(CurrentBlockCount(theirAdd.cltvExpiry.underlying - LNParams.ncFulfillSafetyBlocks + 1))
    assertEquals(Vector(ExpiredHtlcInNormalChannel(fixture.channelId, sentExpiredRouted = false, expiredReceivedRevealed = true)), inChannel(errors))
  }

  @Test
  def revealedPreimageIsKeptWhenPeerDisconnects: Unit = {
    val (theirAdd1, theirAdd2) = (fixture.add(0L, MilliSatoshi(50000000L), preimage1), fixture.add(1L, MilliSatoshi(60000000L), preimage2))
    start

    // They offer an HTLC and sign it, we revoke and sign it too: this HTLC gets cross-signed once they revoke, but they hold this revocation back
    val Seq(heldRevocation1) = theyGet(weGet(theyOffer(theirAdd1), theySign))
    inChannel { revealed = Set(preimage1) }

    // They offer and sign another HTLC first, and send that revocation right after: we sign another HTLC at once, so a preimage is sent when we can not sign its fulfill
    val reply = weGet(theyOffer(theirAdd2), theySign, heldRevocation1)
    assertTrue(reply contains UpdateFulfillHtlc(fixture.channelId, theirAdd1.id, preimage1))

    // They have a preimage now, so they hold the next revocation back too, and disconnect
    val Seq(heldRevocation2) = theyGet(reply)
    weGet(CMD_SOCKET_OFFLINE)

    assertHtlcIsSafe(theirAdd1, preimage1, ourCommits.remoteNextCommitInfo.left.get.nextRemoteCommit)

    // They come back and follow the protocol this time: they get our fulfill once again and then get our signature which they find valid
    val retransmitted = weGet(theyReconnect)
    assertEquals(OPEN, inChannel(chan.state))
    assertEquals(1, retransmitted.count(_.isInstanceOf[UpdateFulfillHtlc]))
    assertEquals(0, retransmitted.count(_.isInstanceOf[CommitSig]))
    theyGet(retransmitted)

    val signed = weGet(heldRevocation2)
    assertEquals(0, signed.count(_.isInstanceOf[UpdateFulfillHtlc]))
    assertEquals(1, signed.count(_.isInstanceOf[CommitSig]))
    theyGet(signed)

    assertEquals(Set(theirAdd2), theirs.localCommit.spec.htlcs.map(_.add))
  }

  @Test
  def preimageRevealedWhileOfflineIsKept: Unit = {
    val theirAdd = fixture.add(0L, MilliSatoshi(50000000L), preimage1)
    start

    // Their HTLC gets cross-signed, but this is not a whole payment yet, so its preimage is not revealed
    val revocations = theyGet(weGet(theyOffer(theirAdd), theySign))
    weGet(revocations:_*)
    weGet(CMD_SOCKET_OFFLINE)

    // The rest of a payment comes through another channel: a preimage is revealed there, and a channel which is offline gets the same command
    weGet(CMD_FULFILL_HTLC(preimage1, theirAdd))
    assertHtlcIsSafe(theirAdd, preimage1, ourCommits.remoteCommit)

    // Our fulfill is sent once they are back, and they find our signature valid
    inChannel { revealed = Set(preimage1) }
    val retransmitted = weGet(theyReconnect)
    assertEquals(OPEN, inChannel(chan.state))
    assertEquals(1, retransmitted.count(_.isInstanceOf[UpdateFulfillHtlc]))
    assertEquals(1, retransmitted.count(_.isInstanceOf[CommitSig]))
    theyGet(retransmitted)

    assertTrue(theirs.localCommit.spec.htlcs.isEmpty)
  }
}
