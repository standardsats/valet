package immortan

import fr.acinq.bitcoin._
import fr.acinq.eclair._
import fr.acinq.eclair.blockchain.bitcoind.rpc.Error
import fr.acinq.eclair.blockchain.electrum.ElectrumClient.BroadcastTransaction
import fr.acinq.eclair.blockchain.electrum.ElectrumEclairWallet
import fr.acinq.eclair.blockchain.electrum.db.{CompleteChainWalletInfo, SigningWallet}
import fr.acinq.eclair.blockchain.{BroadcastResult, EclairWallet, WatchConfirmed}
import fr.acinq.eclair.channel._
import fr.acinq.eclair.transactions.Transactions.InputInfo
import fr.acinq.eclair.wire.ChannelCodecs.{cancelTxsCodec, persistentDataCodec}
import fr.acinq.eclair.wire.{ChannelReestablish, FundingSigned}
import immortan.Channel.{CLOSING, SLEEPING, WAIT_FUNDING_DONE}
import immortan.sqlite.SQLiteLog
import org.junit.Assert.{assertEquals, assertFalse, assertTrue}
import org.junit.Test
import scodec.bits.ByteVector

import scala.concurrent.duration._
import scala.concurrent.{Await, Future}

class FundingCancelSpec {
  val watch = new HtlcOutputWatchSpec
  val harness: RevealedPreimageSpec = watch.unrevoked.harness
  val forged = new fr.acinq.eclair.ForgedTxSpec

  LNParams.logBag = new SQLiteLog(null) { override def put(tag: String, content: String): Unit = () }

  def takesCoin(amount: Long, script: ByteVector): Transaction =
    Transaction(version = 2, TxIn(OutPoint(ByteVector32.One, 0), ByteVector.empty, TxIn.SEQUENCE_FINAL) :: Nil, TxOut(Satoshi(amount), script) :: Nil, lockTime = 0L)

  // Both of these take the same coin back to a wallet
  val fundingTx: Transaction = takesCoin(1000000L, harness.commitInput.txOut.publicKeyScript)
  val (cancelTx, nextCancelTx) = (takesCoin(999000L, forged.walletScript), takesCoin(998000L, forged.walletScript))

  val waiting: DATA_WAIT_FOR_FUNDING_CONFIRMED = {
    val commits = harness.commitsOf(harness.ourParams, harness.theirParams, localBalance = MilliSatoshi(400000000L), remoteBalance = MilliSatoshi(600000000L))
    val commitInput = InputInfo(OutPoint(fundingTx, 0), fundingTx.txOut.head, harness.commitInput.redeemScript)
    DATA_WAIT_FOR_FUNDING_CONFIRMED(commits.copy(commitInput = commitInput), Some(fundingTx), waitingSince = 1L, Right(FundingSigned(commits.channelId, ByteVector64.Zeroes)))
  }

  val reestablish: ChannelReestablish = ChannelReestablish(waiting.channelId, 1L, 0L, Crypto.PrivateKey(ByteVector32.One), Crypto.PrivateKey(ByteVector32.One).publicKey)

  // A channel which is loaded, and a wallet which it gives its funding tx to
  def withChannel(test: (ChannelNormal, ChannelMaster) => Unit): Unit = watch.withWatcher {
    val info = CompleteChainWalletInfo(SigningWallet(EclairWallet.BIP84, isRemovable = false), ByteVector.empty, Satoshi(0L), label = "test", isCoinControlOn = false)
    LNParams.chainWallets = LNParams.chainWallets.copy(wallets = ElectrumEclairWallet(LNParams.chainWallets.watcher, forged.ewt, info) :: Nil)
    val (chan, master) = (load(waiting), new ChannelMaster(new MemoryPaymentBag, new MemoryChannelBag, null, null))
    master.all = Map(waiting.channelId -> chan)
    test(chan, master)
  }

  def load(data: PersistentChannelData): ChannelNormal = {
    val chan = watch.makeChannel
    harness.inChannel(chan process data)
    assertEquals(SLEEPING, chan.state)
    watch.askedByNow
    chan
  }

  // What a channel gives to a wallet once its peer is back
  def sentOnReestablish(chan: ChannelNormal): Vector[Transaction] = {
    harness.inChannel(chan process reestablish)
    assertEquals(WAIT_FUNDING_DONE, chan.state)
    watch.askedByNow.collect { case BroadcastTransaction(tx) => tx }
  }

  def cancelTxs(data: Any): List[Transaction] = data.asInstanceOf[DATA_WAIT_FOR_FUNDING_CONFIRMED].cancelTxs

  def cancel(master: ChannelMaster, tx: Transaction, lostTxid: ByteVector32, result: => BroadcastResult): BroadcastResult = {
    val broadcasted = Await.result(master.cancelFunding(tx, Set(lostTxid))(Future.successful(result)), 10.seconds)
    harness.inChannel(())
    broadcasted
  }

  def isWatched(tx: Transaction): Boolean = watch.askedByNow.exists {
    case WatchConfirmed(_, txid, _, depth, BITCOIN_TX_CONFIRMED(tx1)) => txid == tx.txid && tx1 == tx && depth == LNParams.minDepthBlocks
    case _ => false
  }

  @Test
  def fundingTxIsSentAgainUnlessItIsCancelled: Unit = withChannel { (chan, master) =>
    assertEquals(Vector(fundingTx), sentOnReestablish(chan))
    assertEquals(MilliSatoshi(400000000L), Channel.totalBalance(chan :: Nil))

    // A channel knows it before anyone gets a tx
    assertEquals(BroadcastResult.Sent, cancel(master, cancelTx, fundingTx.txid, { assertEquals(List(cancelTx), cancelTxs(watch.stored.get)); BroadcastResult.Sent }))
    assertTrue(isWatched(cancelTx))
    assertEquals(Vector.empty, sentOnReestablish(chan))

    // These coins are a part of a balance of a wallet now
    assertEquals(MilliSatoshi(0L), Channel.totalBalance(chan :: Nil))

    // An app is started once again
    val chan1 = watch.makeChannel
    harness.inChannel(chan1 process watch.stored.get)
    assertTrue(isWatched(cancelTx))
    assertEquals(Vector.empty, sentOnReestablish(chan1))
    assertEquals(MilliSatoshi(0L), Channel.totalBalance(chan1 :: Nil))
  }

  @Test
  def channelIsRemovedOnceItsFundingTxIsLost: Unit = withChannel { (chan, master) =>
    cancel(master, cancelTx, fundingTx.txid, BroadcastResult.Sent)
    assertEquals(Vector.empty, watch.bag.deleted)

    harness.inChannel(chan process watch.confirmed(cancelTx))
    assertEquals(CLOSING, chan.state)
    assertEquals(Vector(waiting.channelId), watch.bag.deleted)
    assertEquals(MilliSatoshi(0L), Channel.totalBalance(chan :: Nil))
  }

  // Nobody has a cancelling tx in these cases, or it is not known if anyone has
  @Test
  def fundingTxIsKeptIfItIsNotCancelledAfterAll: Unit = {
    val rejected = BroadcastResult.fromError(Error(26, "min relay fee not met, paid 152 < 153"))
    val unknown = BroadcastResult.fromError(Error(-32603, "temporary backend issue"))

    for ((result, isCancelled) <- Seq(BroadcastResult.NotSent -> false, rejected -> false, unknown -> true)) withChannel { (chan, master) =>
      assertEquals(result, cancel(master, cancelTx, fundingTx.txid, result))
      assertEquals(if (isCancelled) List(cancelTx) else Nil, cancelTxs(watch.stored.get))
      assertEquals(if (isCancelled) Vector.empty else Vector(fundingTx), sentOnReestablish(chan))
    }

    // A server has refused it later
    withChannel { (chan, master) =>
      cancel(master, cancelTx, fundingTx.txid, BroadcastResult.Sent)
      harness.inChannel(master keepFunding cancelTx)
      assertEquals(Vector(fundingTx), sentOnReestablish(chan))
      assertEquals(MilliSatoshi(400000000L), Channel.totalBalance(chan :: Nil))
    }
  }

  // Any of them may get to a block
  @Test
  def cancellingTxMayBeReplacedToo: Unit = withChannel { (chan, master) =>
    cancel(master, cancelTx, fundingTx.txid, BroadcastResult.Sent)
    watch.askedByNow
    cancel(master, nextCancelTx, cancelTx.txid, BroadcastResult.Sent)
    assertEquals(List(cancelTx, nextCancelTx), cancelTxs(watch.stored.get))
    assertTrue(isWatched(nextCancelTx))

    harness.inChannel(chan process watch.confirmed(nextCancelTx))
    assertEquals(Vector(waiting.channelId), watch.bag.deleted)
  }

  @Test
  def otherChannelsAreNotTouched: Unit = withChannel { (chan, master) =>
    cancel(master, cancelTx, ByteVector32.Zeroes, BroadcastResult.Sent)
    assertEquals(None, watch.stored)
    assertEquals(Vector(fundingTx), sentOnReestablish(chan))
  }

  // A commit tx spends a funding tx, so it would be sent for nothing and a channel would forget that it is being cancelled
  @Test
  def cancelledChannelIsNotForceClosed: Unit = withChannel { (chan, master) =>
    cancel(master, cancelTx, fundingTx.txid, BroadcastResult.Sent)
    harness.inChannel(chan process CMD_CLOSE(None, force = true))
    assertEquals(List(cancelTx), cancelTxs(chan.data))
    assertFalse(watch.askedByNow.exists { case _: fr.acinq.eclair.blockchain.PublishAsap => true case _ => false })
  }

  @Test
  def cancellingTxsAreStoredAndOldDataIsRead: Unit = {
    for (data <- Seq(waiting, waiting.copy(cancelTxs = cancelTx :: nextCancelTx :: Nil))) {
      val bytes = persistentDataCodec.encode(data).require.toByteVector
      assertEquals(data, persistentDataCodec.decode(bytes.toBitVector).require.value)
    }

    // An older version has stored the same fields without these txs
    val old = persistentDataCodec.encode(waiting).require.dropRight(cancelTxsCodec.encode(Nil).require.size)
    assertEquals(waiting, persistentDataCodec.decode(old.toByteVector.toBitVector).require.value)
  }
}
