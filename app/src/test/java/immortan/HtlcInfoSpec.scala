package immortan

import java.util.concurrent.{CountDownLatch, TimeUnit}

import fr.acinq.bitcoin._
import fr.acinq.eclair._
import fr.acinq.eclair.blockchain.{TxConfirmedAt, WatchEventConfirmed}
import fr.acinq.eclair.channel.Helpers.Closing
import fr.acinq.eclair.channel._
import fr.acinq.eclair.transactions.DirectedHtlc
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

  // Their HTLC gets cross-signed and then fulfilled: this returns their commit tx which has this HTLC, it is revoked by now
  def theirRevokedCommitTx: Transaction = {
    start
    weGet(theyGet(weGet(theyOffer(theirAdd), theySign)):_*)
    val commitTx = theirs.localCommit.publishableTxs.commitTx.tx
    weGet(theyGet(weGet(CMD_FULFILL_HTLC(preimage1, theirAdd), CMD_SIGN)):_*)
    assertTrue(bag.htlcInfos(commitNumer = 1L).nonEmpty)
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

  // They have offered and signed an HTLC, we sign it now: once they have our signature they have a commit tx with this HTLC
  // This returns what a channel which stores HTLC infos in a given way has sent to a peer
  def weSignTheirHtlc(onStore: => Unit)(onSend: => Unit): Vector[LightningMessage] = {
    var sent = Vector.empty[LightningMessage]

    val channelBag = new MemoryChannelBag {
      override def putHtlcInfos(htlcs: Seq[DirectedHtlc], sid: Long, commitNumber: Long): Unit = {
        onStore
        super.putHtlcInfos(htlcs, sid, commitNumber)
        stored.countDown
      }
    }

    val channel = new ChannelNormal(channelBag) {
      def SEND(messages: LightningMessage*): Unit = { sent ++= messages; onSend }
      def STORE(data1: PersistentChannelData): PersistentChannelData = data1
    }

    val commits = commitsOf(ourParams, theirParams, localBalance = MilliSatoshi(400000000L), remoteBalance = MilliSatoshi(600000000L))
    val commits1 = commits.copy(remoteChanges = RemoteChanges(proposed = Nil, acked = theirAdd :: Nil), remoteNextHtlcId = 1L)

    inChannel {
      channel.become(DATA_NORMAL(commits1, shortChannelId = 1L), OPEN)
      channel process CMD_SIGN
    }

    inChannel(sent)
  }

  val (signatureSent, stored) = (new CountDownLatch(1), new CountDownLatch(1))

  @Test
  def htlcInfosAreStoredBeforeOurSignatureIsSent: Unit = {
    var storedOnSignature = Option.empty[Boolean]
    // Storage takes a while: a channel which does not wait for it sends a signature in the meantime, and this is seen right when a signature is sent
    val sent = weSignTheirHtlc(signatureSent.await(300L, TimeUnit.MILLISECONDS)) {
      storedOnSignature = Some(stored.getCount == 0L)
      signatureSent.countDown
    }

    assertTrue(sent.exists(_.isInstanceOf[CommitSig]))
    assertEquals(Some(true), storedOnSignature)
  }

  @Test
  def signatureIsNotSentWhenHtlcInfosAreNotStored: Unit = {
    // A peer who has our signature has a commit tx whose HTLC outputs can not be punished once that tx is revoked
    val sent = weSignTheirHtlc(throw new RuntimeException("No space left"))(none)
    assertEquals(Vector.empty, sent)
  }

  @Test
  def closedChannelRemovesItsOwnHtlcInfos: Unit = {
    theirRevokedCommitTx
    close(chan)

    assertEquals(Vector(fixture.channelId), bag.deleted)
    assertTrue(bag.htlcInfos(commitNumer = 1L).isEmpty)
  }
}
