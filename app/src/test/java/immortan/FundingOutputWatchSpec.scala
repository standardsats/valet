package immortan

import fr.acinq.bitcoin.{OutPoint, Satoshi, Transaction, TxIn, TxOut}
import fr.acinq.eclair.blockchain._
import fr.acinq.eclair.channel.Helpers.Closing
import fr.acinq.eclair.channel._
import org.junit.Assert.{assertEquals, assertFalse, assertTrue}
import org.junit.Test
import scodec.bits.ByteVector

class FundingOutputWatchSpec {
  val watch = new HtlcOutputWatchSpec
  val unrevoked: UnrevokedHtlcSpec = watch.unrevoked

  def fundingOutPoint: OutPoint = unrevoked.ours.commitInput.outPoint

  // A tx which both sides have signed to close a channel: it takes a funding output, as any commit tx does
  def closingTx: Transaction = {
    val txIn = TxIn(fundingOutPoint, signatureScript = ByteVector.empty, sequence = 0xffffffffL)
    Transaction(version = 2, txIn :: Nil, TxOut(Satoshi(900000L), unrevoked.ours.commitInput.txOut.publicKeyScript) :: Nil, lockTime = 0L)
  }

  @Test
  def fundingOutputOfLoadedClosingChannelIsWatched: Unit = watch.withWatcher {
    unrevoked.weOfferAndBothSign
    val (theirCommitTx, _) = unrevoked.theirTxs(unrevoked.harness.preimage1)
    val Seq(Tuple2(_, htlcOutPoint)) = Closing.outgoingHtlcOutputs(unrevoked.ours, theirCommitTx)

    // We have published a tx which closes a channel, it is not in a chain yet, and an app is started once again
    val chan = watch.makeChannel
    unrevoked.harness.inChannel(chan process DATA_CLOSING(unrevoked.ours, waitingSince = 0L, mutualCloseProposed = closingTx :: Nil, mutualClosePublished = closingTx :: Nil))
    assertTrue(watch.isWatched(watch.askedByNow, fundingOutPoint))

    // A peer publishes its commit tx in place of that tx: our HTLC is there, and a channel which does not see this tx never takes it back
    unrevoked.harness.inChannel(chan process WatchEventSpent(BITCOIN_FUNDING_SPENT, theirCommitTx))
    assertEquals(Some(theirCommitTx), chan.data.asInstanceOf[DATA_CLOSING].remoteCommitPublished.map(_.commitTx))
    assertTrue(watch.isWatched(watch.askedByNow, htlcOutPoint))
  }

  @Test
  def fundingOutputIsNotWatchedOnceCommitTxIsConfirmed: Unit = watch.withWatcher {
    val (chan, theirCommitTx, _, _) = watch.theyPublishCommitTx
    assertTrue(watch.isWatched(watch.askedByNow, fundingOutPoint))

    // No other tx can take a funding output once a commit tx is deep enough in a chain
    unrevoked.harness.inChannel(chan process watch.confirmed(theirCommitTx))
    watch.askedByNow

    unrevoked.harness.inChannel(watch.makeChannel process watch.stored.get)
    assertFalse(watch.isWatched(watch.askedByNow, fundingOutPoint))
  }
}
