package immortan

import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}

import fr.acinq.bitcoin.{ByteVector32, ByteVector64, Crypto}
import fr.acinq.eclair._
import fr.acinq.eclair.blockchain.CurrentBlockCount
import fr.acinq.eclair.channel._
import fr.acinq.eclair.transactions.RemoteFulfill
import fr.acinq.eclair.wire._
import immortan.crypto.Tools.none
import immortan.fsm.PreimageCheck
import org.junit.Assert.{assertEquals, assertTrue}
import org.junit.Test
import scodec.bits.ByteVector

import scala.concurrent.duration._
import scala.concurrent.{Await, Future}

class HostedPreimageSpec {
  val harness = new RevealedPreimageSpec
  val fixture: RemoteCommitClaimSpec = harness.fixture
  val preimage: ByteVector32 = harness.preimage1
  val ourAdd: UpdateAddHtlc = fixture.add(0L, MilliSatoshi(50000000L), preimage)
  val remoteInfo: RemoteNodeInfo = RemoteNodeInfo(fixture.key(40).publicKey, NodeAddress.unresolved(9735, 127, 0, 0, 1), "host")

  // A hosted channel which has one HTLC of ours
  val commits: HostedCommits = {
    val init = InitHostedChannel(UInt64(1000000000L), htlcMinimumMsat = MilliSatoshi(1L), maxAcceptedHtlcs = 10, channelCapacityMsat = MilliSatoshi(1000000000L), initialClientBalanceMsat = MilliSatoshi(0L), initialRate = MilliSatoshi(0L), USD())
    ChannelHosted.restoreCommits(LastCrossSignedState(isHost = false, refundScriptPubKey = ByteVector.empty, init, blockDay = 0L, localBalanceMsat = MilliSatoshi(350000000L), remoteBalanceMsat = MilliSatoshi(600000000L),
      rate = MilliSatoshi(0L), localUpdates = 1L, remoteUpdates = 0L, incomingHtlcs = Nil, outgoingHtlcs = ourAdd :: Nil, remoteSigOfLocal = ByteVector64.Zeroes, localSigOfRemote = ByteVector64.Zeroes), remoteInfo)
  }

  // What happens to a channel, in order: a preimage is told, an HTLC is failed, a channel is stored with ids of HTLCs which are resolved
  var seen = Vector.empty[Any]
  var isStorageBroken = false
  // Checks which a channel has started for its HTLCs which have timed out
  val checks = new LinkedBlockingQueue[PreimageCheck]

  def makeChannel: ChannelHosted = new ChannelHosted {
    def SEND(messages: LightningMessage*): Unit = none
    def STORE(data1: PersistentChannelData): PersistentChannelData = { seen :+= data1.asInstanceOf[HostedCommits].postErrorOutgoingResolvedIds; data1 }
    override def expiredCheck(sentExpired: Set[UpdateAddHtlc]): PreimageCheck = { val check = super.expiredCheck(sentExpired); checks.put(check); check }

    listeners = Set apply new ChannelListener {
      override def addRejectedLocally(reason: LocalReject): Unit = seen :+= reason
      override def fulfillReceived(fulfill: RemoteFulfill): Unit = if (isStorageBroken) throw new RuntimeException("No space left") else seen :+= fulfill
    }
  }

  def loaded: ChannelHosted = {
    val chan = makeChannel
    harness.inChannel(chan process commits)
    chan
  }

  // An id of a hosted channel is made with a key of a wallet, nodes which a check asks for preimages are taken from sync params
  def withWallet[T](work: => T): T = {
    val (secret0, syncParams0, seed) = (LNParams.secret, LNParams.syncParams, fixture.key(50).value)
    LNParams.secret = WalletSecret(LightningNodeKeys.makeFromSeed(seed.toArray), mnemonic = Nil, seed)
    LNParams.syncParams = new SyncParams

    try work finally {
      LNParams.syncParams = syncParams0
      LNParams.secret = secret0
    }
  }

  @Test
  def preimageOfTimedOutHtlcIsStoredBeforeHtlcIsResolved: Unit = withWallet {
    val chan = loaded
    harness.inChannel(chan process HC_CMD_EXPIRED_CHECKED(Set(ourAdd), Map(ourAdd.paymentHash -> preimage)))
    // An HTLC which is resolved is not followed after a restart, so its preimage must be there by then
    assertEquals(Vector(RemoteFulfill(ourAdd, preimage), Set(ourAdd.id)), seen)
    assertTrue(chan.data.asInstanceOf[HostedCommits].localError.isDefined)

    // A result of a check may come once again, nothing is left to do then
    harness.inChannel(chan process HC_CMD_EXPIRED_CHECKED(Set(ourAdd), Map.empty))
    assertEquals(Vector(RemoteFulfill(ourAdd, preimage), Set(ourAdd.id)), seen)
  }

  @Test
  def preimageWhichCheckHasFoundGetsToChannel: Unit = withWallet {
    val chan = loaded
    // A channel starts a check once its HTLC has timed out
    harness.inChannel(chan process CurrentBlockCount(ourAdd.cltvExpiry.underlying + 1L))
    val check = checks.poll(10L, TimeUnit.SECONDS)
    // A check works in a thread of its own, it is started there by now
    assertEquals(PreimageCheck.OPERATIONAL, Await.result(Future(check.state)(check.context), 10.seconds))

    // A node which was asked has a preimage, a check is done once all preimages are found: its result must get to a channel and not to a check itself
    Await.result(Future { check.become(check.merge(check.data, ReplyPreimages(preimage :: Nil)), PreimageCheck.OPERATIONAL); check doCheck false }(check.context), 10.seconds)
    harness.inChannel(none)

    assertEquals(Vector(RemoteFulfill(ourAdd, preimage), Set(ourAdd.id)), seen)
    assertEquals(Set.empty, chan.data.asInstanceOf[HostedCommits].allOutgoing)
  }

  @Test
  def htlcWhichHostHasFulfilledIsNotFailedByCheck: Unit = withWallet {
    val chan = loaded
    // A host sends a fulfill while a check is running: a new state is not signed yet, so an HTLC is still in a channel
    harness.inChannel(chan process UpdateFulfillHtlc(ourAdd.channelId, ourAdd.id, preimage))
    assertEquals(Set(ourAdd), chan.data.asInstanceOf[HostedCommits].allOutgoing)

    // A check has found nothing, an HTLC is not failed: a host has given its preimage
    harness.inChannel(chan process HC_CMD_EXPIRED_CHECKED(Set(ourAdd), Map.empty))
    assertEquals(Vector(RemoteFulfill(ourAdd, preimage), RemoteFulfill(ourAdd, preimage), Set(ourAdd.id)), seen)
  }

  @Test
  def timedOutHtlcIsFailedWhenNoPreimageIsFound: Unit = withWallet {
    val chan = loaded
    harness.inChannel(chan process HC_CMD_EXPIRED_CHECKED(Set(ourAdd), Map.empty))
    assertEquals(Vector(Set(ourAdd.id), InPrincipleNotSendable(ourAdd)), seen)
    assertEquals(Set.empty, chan.data.asInstanceOf[HostedCommits].allOutgoing)
  }

  @Test
  def fulfillIsNotTakenWhenItsPreimageIsNotStored: Unit = withWallet {
    val chan = loaded
    isStorageBroken = true
    harness.inChannel(chan process UpdateFulfillHtlc(ourAdd.channelId, ourAdd.id, preimage))
    // A channel which has taken a fulfill would sign a state which has no HTLC, and a preimage would be nowhere by then
    assertEquals(Nil, chan.data.asInstanceOf[HostedCommits].nextRemoteUpdates)

    isStorageBroken = false
    harness.inChannel(chan process UpdateFulfillHtlc(ourAdd.channelId, ourAdd.id, preimage))
    assertEquals(UpdateFulfillHtlc(ourAdd.channelId, ourAdd.id, preimage) :: Nil, chan.data.asInstanceOf[HostedCommits].nextRemoteUpdates)
    assertEquals(Vector(RemoteFulfill(ourAdd, preimage)), seen)
  }
}
