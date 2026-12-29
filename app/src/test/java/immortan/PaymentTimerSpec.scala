package immortan

import java.util.concurrent.{CountDownLatch, TimeUnit}

import fr.acinq.bitcoin.ByteVector32
import fr.acinq.eclair._
import fr.acinq.eclair.channel.{CMD_FULFILL_HTLC, ReasonableLocal}
import fr.acinq.eclair.payment.IncomingPaymentPacket
import fr.acinq.eclair.transactions.RemoteFulfill
import fr.acinq.eclair.wire._
import immortan.crypto.Tools._
import immortan.fsm._
import immortan.sqlite._
import immortan.utils._
import org.junit.Assert.{assertEquals, assertTrue}
import org.junit.Test
import scodec.bits.ByteVector

import scala.collection.mutable
import scala.concurrent.duration._
import scala.concurrent.{Await, Future}
import scala.util.{Failure, Success, Try}

// Knows no payment and keeps nothing, a test overrides what it needs
class MemoryPaymentBag extends PaymentBag {
  def getPreimage(hash: ByteVector32): Try[ByteVector32] = Failure(new NoSuchElementException)
  def getPaymentInfo(paymentHash: ByteVector32): Try[PaymentInfo] = Failure(new NoSuchElementException)
  def addSearchablePayment(search: String, paymentHash: ByteVector32): Unit = none
  def setPreimage(paymentHash: ByteVector32, preimage: ByteVector32): Unit = none
  def updOkIncoming(receivedAmount: MilliSatoshi, paymentHash: ByteVector32): Unit = none
  def addRelayedPreimageInfo(fullTag: FullPaymentTag, preimage: ByteVector32, relayed: MilliSatoshi, earned: MilliSatoshi): Unit = none
  def replaceOutgoingPayment(prex: PaymentRequestExt, description: PaymentDescription, action: Option[PaymentAction], finalAmount: MilliSatoshi, balanceSnap: MilliSatoshi, fiatRateSnap: Fiat2Btc, chainFee: MilliSatoshi, seenAt: Long): Unit = none
  def replaceIncomingPayment(prex: PaymentRequestExt, preimage: ByteVector32, description: PaymentDescription, balanceSnap: MilliSatoshi, fiatRateSnap: Fiat2Btc): Unit = none
  def updDescription(description: PaymentDescription, paymentHash: ByteVector32): Unit = none
  def updOkOutgoing(fulfill: RemoteFulfill, fee: MilliSatoshi): Unit = none
  def updAbortedOutgoing(paymentHash: ByteVector32): Unit = none
  def removePaymentInfo(paymentHash: ByteVector32): Unit = none
  def searchPayments(rawSearchQuery: String): RichCursor = null
  def listRecentRelays(limit: Int): RichCursor = null
  def listRecentPayments(limit: Int): RichCursor = null
  def listPendingSecrets: Iterable[ByteVector32] = Nil
  def paymentSummary: Try[PaymentSummary] = Failure(new NoSuchElementException)
  def relaySummary: Try[RelaySummary] = Failure(new NoSuchElementException)
  def toRelayedPreimageInfo(rc: RichCursor): RelayedPreimageInfo = null
  def toPaymentInfo(rc: RichCursor): PaymentInfo = null
}

class PaymentTimerSpec {
  val fixture = new RemoteCommitClaimSpec
  val (preimage, paymentSecret) = (ByteVector32(ByteVector.fill(32)(1)), ByteVector32(ByteVector.fill(32)(9)))
  val theirAdd: UpdateAddHtlc = fixture.add(0L, MilliSatoshi(50000000L), preimage)

  val local: ReasonableLocal = ReasonableLocal(IncomingPaymentPacket.FinalPacket(theirAdd, PaymentOnion.createSinglePartPayload(theirAdd.amountMsat, theirAdd.cltvExpiry, paymentSecret, paymentMetadata = None)), fixture.key(50))
  val inFlight: InFlightPayments = InFlightPayments(out = Map.empty, in = Map(local.fullTag -> List(local)))
  val (storing, stored) = (new CountDownLatch(1), new CountDownLatch(1))

  // A preimage is known, and the first write of a payment which is received takes a while here
  val payBag: PaymentBag = new MemoryPaymentBag {
    override def getPreimage(hash: ByteVector32): Try[ByteVector32] = Success(preimage)

    override def addSearchablePayment(search: String, paymentHash: ByteVector32): Unit = {
      storing.countDown
      stored.await(10L, TimeUnit.SECONDS)
    }
  }

  var commands = Vector.empty[Any]
  var receiver: IncomingPaymentReceiver = _

  val master: ChannelMaster = new ChannelMaster(payBag, new MemoryChannelBag, null, null) {
    // An HTLC of this payment is cross-signed all the time, so an FSM gets it each time
    override def notifyResolvers: Unit = receiver doProcess inFlight
  }

  @Test
  def timerDoesNotFailPaymentWhichIsBeingRevealed: Unit = {
    master.sendTo = (command, _) => master.synchronized(commands :+= command)
    receiver = new IncomingPaymentReceiver(local.fullTag, master)

    // A whole payment is here, so its preimage gets revealed: this is recorded first, a thread of channels does that
    Future(receiver doProcess inFlight)(Channel.channelContext)
    assertTrue(storing.await(10L, TimeUnit.SECONDS))

    // A timer of this payment fires right at this moment, on its own thread
    receiver.delayedCMDWorker.process(IncomingPaymentProcessor.CMDTimeout, receiver.timerNumber -> receiver.TOTAL_INTERVAL_SECONDS)
    stored.countDown

    for (_ <- 1 to 10) Await.result(Future(none)(Channel.channelContext), 10.seconds)
    // A payment is recorded as received, so its HTLC must be fulfilled and never failed
    assertEquals(Vector(CMD_FULFILL_HTLC(preimage, theirAdd)), master.synchronized(commands))
  }

  @Test
  def timerDoesNotFailPaymentWhichIsBeingSent: Unit = {
    val harness = new RevealedPreimageSpec
    var failed = Vector.empty[OutgoingPaymentSenderData]
    val (assigning, assigned) = (new CountDownLatch(1), new CountDownLatch(1))
    val cnc = ChanAndCommits(harness.chan, harness.commitsOf(harness.ourParams, harness.theirParams, localBalance = MilliSatoshi(400000000L), remoteBalance = MilliSatoshi(600000000L)))

    val opm = new OutgoingPaymentMaster(master) {
      // A channel is online again and it can send a whole payment, finding that out takes a while here
      override def rightNowSendable(chans: Iterable[Channel], maxFee: MilliSatoshi): mutable.Map[ChanAndCommits, MilliSatoshi] = {
        assigning.countDown
        assigned.await(10L, TimeUnit.SECONDS)
        mutable.Map(cnc -> theirAdd.amountMsat)
      }
    }

    val listener = new OutgoingPaymentListener {
      override def wholePaymentFailed(data: OutgoingPaymentSenderData): Unit = master.synchronized(failed :+= data)
    }

    val fullTag = FullPaymentTag(theirAdd.paymentHash, paymentSecret, PaymentTagTlv.LOCALLY_SENT)
    val cmd = SendMultiPart(fullTag, Right(LNParams.minInvoiceExpiryDelta), SplitInfo(theirAdd.amountMsat, theirAdd.amountMsat), LNParams.routerConf, fixture.key(60).publicKey, None, None)
    val sender = new OutgoingPaymentSender(fullTag, listener :: Nil, opm)

    // A payment waits for a channel to get online, then a channel does get online: a thread of channels starts to send a payment
    sender.become(OutgoingPaymentSenderData(cmd, Map(WaitForChanOnline(fixture.key(61), theirAdd.amountMsat).tuple)), PaymentStatus.PENDING)
    Future(sender doProcess OutgoingPaymentMaster.CMDChanGotOnline)(Channel.channelContext)
    assertTrue(assigning.await(10L, TimeUnit.SECONDS))

    // A timer which aborts a waiting payment fires right at this moment, on its own thread
    sender.delayedCMDWorker.process(OutgoingPaymentMaster.CMDAbort, sender.timerNumber -> sender.TOTAL_INTERVAL_SECONDS)
    assigned.countDown

    for (_ <- 1 to 10) Await.result(Future(none)(Channel.channelContext), 10.seconds)
    sender.delayedCMDWorker.unsubscribeCurrentWork
    // A payment is being sent, so a user must not be told that it has failed: a user would pay once again then
    assertEquals(PaymentStatus.PENDING, sender.state)
    assertEquals(Vector.empty, master.synchronized(failed))
  }

  @Test
  def timeoutOfTimerWhichWasStartedAgainIsDropped: Unit = {
    master.sendTo = (command, _) => master.synchronized(commands :+= command)
    receiver = new IncomingPaymentReceiver(local.fullTag, master)

    val busy = Future {
      // A timer fires on its own thread while a thread of channels is busy, so its last tick waits in a queue
      receiver.delayedCMDWorker.process(IncomingPaymentProcessor.CMDTimeout, receiver.timerNumber -> receiver.TOTAL_INTERVAL_SECONDS)
      // One more part of a payment is seen before that tick is handled: a timer is started once again
      receiver doProcess local
    } (Channel.channelContext)

    Await.result(busy, 10.seconds)
    for (_ <- 1 to 10) Await.result(Future(none)(Channel.channelContext), 10.seconds)
    // A payment has a whole new timeout to get the rest of its parts, so it is not failed
    assertEquals(IncomingPaymentProcessor.RECEIVING, receiver.state)
    assertEquals(Vector.empty, master.synchronized(commands))

    val timer = Future {
      val oldTimer = receiver.timerNumber
      // This time a timer is started once again first, and the last tick of an old timer comes right after that: its thread was about to pass that tick
      receiver doProcess local
      receiver.delayedCMDWorker.process(IncomingPaymentProcessor.CMDTimeout, oldTimer -> receiver.TOTAL_INTERVAL_SECONDS)
      receiver.timerNumber
    } (Channel.channelContext)

    val newTimer = Await.result(timer, 10.seconds)
    for (_ <- 1 to 10) Await.result(Future(none)(Channel.channelContext), 10.seconds)
    val (secondsLeft, timerNow) = Await.result(Future(receiver.secondsLeft -> receiver.timerNumber)(Channel.channelContext), 10.seconds)
    receiver.delayedCMDWorker.unsubscribeCurrentWork

    // A payment is not failed, and a new timer is neither stopped nor changed by an old one
    assertEquals(IncomingPaymentProcessor.RECEIVING, receiver.state)
    assertEquals(Vector.empty, master.synchronized(commands))
    // A tick of an old timer would leave no seconds at all, ticks of a new one take them away one by one
    assertTrue(secondsLeft > 0L)
    assertEquals(newTimer, timerNow)
  }

  @Test
  def abortOfTimerWhichWasStartedAgainIsDropped: Unit = {
    var failed = Vector.empty[OutgoingPaymentSenderData]
    val listener = new OutgoingPaymentListener { override def wholePaymentFailed(data: OutgoingPaymentSenderData): Unit = master.synchronized(failed :+= data) }
    val fullTag = FullPaymentTag(theirAdd.paymentHash, paymentSecret, PaymentTagTlv.LOCALLY_SENT)

    val cmd = SendMultiPart(fullTag, Right(LNParams.minInvoiceExpiryDelta), SplitInfo(theirAdd.amountMsat, theirAdd.amountMsat), LNParams.routerConf, fixture.key(60).publicKey, None, None)
    val sender = new OutgoingPaymentSender(fullTag, listener :: Nil, new OutgoingPaymentMaster(master))

    val busy = Future {
      // A part of a payment waits for a channel to get online, a timer which aborts it fires while a thread of channels is busy
      sender.become(OutgoingPaymentSenderData(cmd, Map(WaitForChanOnline(fixture.key(61), theirAdd.amountMsat).tuple)), PaymentStatus.PENDING)
      sender.delayedCMDWorker.replaceWork(OutgoingPaymentMaster.CMDAbort)
      sender.delayedCMDWorker.process(OutgoingPaymentMaster.CMDAbort, sender.timerNumber -> sender.TOTAL_INTERVAL_SECONDS)
      // Parts are assigned to channels once again before that tick is handled, this starts a timer once again
      sender.delayedCMDWorker.replaceWork(OutgoingPaymentMaster.CMDAbort)
    } (Channel.channelContext)

    Await.result(busy, 10.seconds)
    for (_ <- 1 to 10) Await.result(Future(none)(Channel.channelContext), 10.seconds)
    Await.result(Future(sender.delayedCMDWorker.unsubscribeCurrentWork)(Channel.channelContext), 10.seconds)
    // A part has a whole new timeout to wait for its channel
    assertEquals(PaymentStatus.PENDING, sender.state)
    assertEquals(Vector.empty, master.synchronized(failed))
  }
}
