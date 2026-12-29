package immortan

import fr.acinq.bitcoin._
import fr.acinq.eclair._
import fr.acinq.eclair.blockchain.{TxConfirmedAt, WatchEventConfirmed}
import fr.acinq.eclair.channel.Helpers.Closing
import fr.acinq.eclair.channel._
import fr.acinq.eclair.wire._
import immortan.Channel.{CLOSING, OPEN}
import immortan.crypto.Tools.none
import org.junit.Assert.{assertEquals, assertTrue}
import org.junit.Test
import scodec.bits.ByteVector

class HtlcInfoSpec {
  val peers = new RevealedPreimageSpec
  import peers._

  val theirAdd: UpdateAddHtlc = fixture.add(0L, MilliSatoshi(50000000L), preimage1)
  val closingTx: Transaction = Transaction(version = 2, txIn = TxIn(commitInput.outPoint, ByteVector.empty, 0xffffffffL) :: Nil, txOut = TxOut(Satoshi(990000L), ourParams.defaultFinalScriptPubKey) :: Nil, lockTime = 0L)

  // HTLC infos are stored by another thread
  def eventually(check: => Boolean): Boolean = (1 to 200).exists { _ => check || { Thread.sleep(25L); false } }

  // Their HTLC gets cross-signed and then fulfilled: this returns their commit tx which has this HTLC, it is revoked by now
  def theirRevokedCommitTx: Transaction = {
    start
    weGet(theyGet(weGet(theyOffer(theirAdd), theySign)):_*)
    val commitTx = theirs.localCommit.publishableTxs.commitTx.tx
    weGet(theyGet(weGet(CMD_FULFILL_HTLC(preimage1, theirAdd), CMD_SIGN)):_*)
    assertTrue(eventually(bag.htlcInfos(commitNumer = 1L).nonEmpty))
    commitTx
  }

  // A channel gets closed by a tx which both sides have signed, this tx gets into a chain
  def close(channel: ChannelNormal): Unit = inChannel {
    channel.become(DATA_CLOSING(channel.data.asInstanceOf[DATA_NORMAL].commitments, System.currentTimeMillis, mutualClosePublished = closingTx :: Nil), CLOSING)
    channel process WatchEventConfirmed(BITCOIN_TX_CONFIRMED(closingTx), TxConfirmedAt(blockHeight = 100, closingTx), txIndex = 1)
  }

  @Test
  def closedChannelKeepsHtlcInfosOfAnotherChannel: Unit = {
    val revokedTx = theirRevokedCommitTx
    val ourShortId = inChannel(chan.data.asInstanceOf[DATA_NORMAL].shortChannelId)
    assertEquals(1, Closing.claimRevokedRemoteCommitTxOutputs(ourCommits, revokedTx, bag, fixture.feeEstimator).get.htlcPenaltyTxs.size)

    val another = new ChannelNormal(bag) {
      def SEND(messages: LightningMessage*): Unit = none
      def STORE(data1: PersistentChannelData): PersistentChannelData = data1
    }

    // A peer of another channel is free to choose its alias: it takes a short id of the first channel, and sends a channel update with this alias
    val anotherCommits = commitsOf(ourParams, theirParams, localBalance = MilliSatoshi(400000000L), remoteBalance = MilliSatoshi(600000000L)).copy(channelId = ByteVector32(ByteVector.fill(32)(7)), updateOpt = None)
    val update = ChannelUpdate(ByteVector64.Zeroes, Block.LivenetGenesisBlock.hash, ourShortId, timestamp = 0L, messageFlags = 1, channelFlags = 0, CltvExpiryDelta(144), MilliSatoshi(1L), MilliSatoshi(1000L), feeProportionalMillionths = 100L, Some(MilliSatoshi(1000000000L)))
    val locked = FundingLocked(anotherCommits.channelId, fixture.key(70).publicKey, TlvStream[FundingLockedTlv](FundingLockedTlv.ShortChannelIdAlias(ourShortId)))

    inChannel {
      another.become(DATA_NORMAL(anotherCommits, shortChannelId = 2L), OPEN)
      another process locked
      another process update
    }

    assertEquals(Some(update), inChannel(another.data.asInstanceOf[DATA_NORMAL].commitments.updateOpt))
    close(another)
    assertEquals(Vector(anotherCommits.channelId), bag.deleted)

    // Once another channel is gone, a peer of the first channel publishes a revoked commit tx: its HTLC output is still punished
    assertEquals(1, Closing.claimRevokedRemoteCommitTxOutputs(ourCommits, revokedTx, bag, fixture.feeEstimator).get.htlcPenaltyTxs.size)
  }

  @Test
  def closedChannelRemovesItsOwnHtlcInfos: Unit = {
    theirRevokedCommitTx
    close(chan)

    assertEquals(Vector(fixture.channelId), bag.deleted)
    assertTrue(bag.htlcInfos(commitNumer = 1L).isEmpty)
  }
}
