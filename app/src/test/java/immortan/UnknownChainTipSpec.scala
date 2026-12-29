package immortan

import fr.acinq.bitcoin.{Block, ByteVector32}
import fr.acinq.eclair._
import fr.acinq.eclair.channel.{CMD_FAIL_HTLC, CMD_FULFILL_HTLC, ReasonableLocal, ReasonableTrampoline}
import fr.acinq.eclair.payment.{Bolt11Invoice, IncomingPaymentPacket}
import fr.acinq.eclair.wire._
import fr.acinq.eclair.router.Router.RouterConf
import immortan.fsm.{IncomingPaymentProcessor, IncomingPaymentReceiver, TrampolineAborted, TrampolinePaymentRelayer}
import com.softwaremill.quicklens._
import org.junit.Assert.{assertEquals, assertTrue}
import org.junit.Test
import scodec.bits.ByteVector

import scala.concurrent.duration._
import scala.concurrent.{Await, Future}
import scala.util.{Success, Try}

class UnknownChainTipSpec {
  val fixture = new RemoteCommitClaimSpec
  val (preimage, paymentSecret) = (ByteVector32(ByteVector.fill(32)(1)), ByteVector32(ByteVector.fill(32)(9)))
  // An expiry of this HTLC is a block 500000
  val theirAdd: UpdateAddHtlc = fixture.add(0L, MilliSatoshi(50000000L), preimage)

  val local: ReasonableLocal = ReasonableLocal(IncomingPaymentPacket.FinalPacket(theirAdd, PaymentOnion.createSinglePartPayload(theirAdd.amountMsat, theirAdd.cltvExpiry, paymentSecret, paymentMetadata = None)), fixture.key(50))
  val invoice: Bolt11Invoice = Bolt11Invoice(Block.LivenetGenesisBlock.hash, Some(theirAdd.amountMsat), theirAdd.paymentHash, paymentSecret, fixture.key(50), "invoice", LNParams.incomingFinalCltvExpiry, extraHops = Nil)

  // This is an invoice of ours which is not paid yet
  val info: PaymentInfo = PaymentInfo(invoice.toString, preimage, PaymentStatus.PENDING, seenAt = 0L, updatedAt = 0L, PaymentDescription(split = None, label = None, semanticOrder = None, invoiceText = "invoice"), PaymentInfo.NO_ACTION,
    theirAdd.paymentHash, paymentSecret, received = theirAdd.amountMsat, sent = MilliSatoshi(0L), fee = MilliSatoshi(0L), balanceSnapshot = MilliSatoshi(0L), fiatRatesString = "{}", chainFee = MilliSatoshi(0L), incoming = 1L)

  val payBag: PaymentBag = new MemoryPaymentBag {
    override def getPaymentInfo(paymentHash: ByteVector32): Try[PaymentInfo] = Success(info)
  }

  var commands = Vector.empty[String]

  val master: ChannelMaster = new ChannelMaster(payBag, new MemoryChannelBag, null, null)

  master.sendTo = (command, _) => command match {
    case _: CMD_FULFILL_HTLC => commands :+= "fulfill"
    case _: CMD_FAIL_HTLC => commands :+= "fail"
    case _ =>
  }

  // A tip of a chain which has just come, and one which is too old to tell how many blocks are left: these are ages in seconds
  val (fresh, old) = (0L, LNParams.maxChainTipAgeSeconds + 60L)
  def timeOfTip(tipAge: Long): Long = System.currentTimeMillis / 1000L - tipAge

  // Runs on a given chain with a tip of a given age and with a router config of this test, puts back what was there before
  def withChainTip[T](blockCount: Long, tipAge: Long = fresh, chainHash: ByteVector32 = Block.LivenetGenesisBlock.hash)(work: => T): T = {
    val (blockCount0, blockTip0) = (LNParams.blockCount.getAndSet(blockCount), LNParams.blockTip.getAndSet(blockCount -> timeOfTip(tipAge)))
    val (chainHash0, routerConf0) = (LNParams.chainHash, LNParams.routerConf)

    LNParams.routerConf = RouterConf(initRouteMaxLength = 20, routeMaxCltv = CltvExpiryDelta(2016))
    LNParams.chainHash = chainHash

    try work finally {
      LNParams.blockTip.set(blockTip0)
      LNParams.blockCount.set(blockCount0)
      LNParams.routerConf = routerConf0
      LNParams.chainHash = chainHash0
    }
  }

  // Commands which a payment sends to a channel: all its HTLCs are there, and a payment is notified once at each of given block counts with tips of given ages
  def commandsAt(tips: (Long, Long)*): Vector[String] = {
    val receiver = new IncomingPaymentReceiver(local.fullTag, master)
    receiver.delayedCMDWorker.unsubscribeCurrentWork
    commands = Vector.empty

    for (Tuple2(blockCount, tipAge) <- tips) withChainTip(blockCount, tipAge) {
      receiver doProcess InFlightPayments(out = Map.empty, in = Map(local.fullTag -> List(local)))
    }

    commands
  }

  val (enoughBlocksLeft, tooFewBlocksLeft) = (theirAdd.cltvExpiry.underlying - LNParams.cltvRejectThreshold, theirAdd.cltvExpiry.underlying - LNParams.cltvRejectThreshold + 1L)

  @Test
  def preimageIsRevealedWhenEnoughBlocksAreLeft: Unit = {
    assertEquals(Vector("fulfill"), commandsAt(enoughBlocksLeft -> fresh))
    assertEquals(Vector("fail"), commandsAt(tooFewBlocksLeft -> fresh))
  }

  @Test
  def preimageIsNotRevealedWhileChainTipIsUnknown: Unit = {
    // No header of a chain is validated yet, so a block count is zero: an HTLC may be about to expire and there is no way to tell
    // A peer who gets a preimage of such an HTLC takes it back on chain by a timeout, and still has a proof of a payment
    assertEquals(Vector.empty, commandsAt(0L -> fresh))
    // A payment waits for a chain tip, then it is treated as usual
    assertEquals(Vector("fulfill"), commandsAt(0L -> fresh, enoughBlocksLeft -> fresh))
    assertEquals(Vector("fail"), commandsAt(0L -> fresh, tooFewBlocksLeft -> fresh))
  }

  @Test
  def preimageIsNotRevealedWhileChainTipIsOld: Unit = {
    // A wallet was cut off its chain for hours and a peer is back first: a block count is what it was then, blocks which came since are not seen
    // So an HTLC looks farther from its expiry than it is, a payment waits for a tip which is fresh
    assertEquals(Vector.empty, commandsAt(enoughBlocksLeft -> old))
    assertEquals(Vector("fulfill"), commandsAt(enoughBlocksLeft -> old, enoughBlocksLeft -> fresh))
    assertEquals(Vector("fail"), commandsAt(enoughBlocksLeft -> old, tooFewBlocksLeft -> fresh))
  }

  @Test
  def timeOfTipSaysNothingAboutBlockCountOfAnotherTip: Unit = {
    val receiver = new IncomingPaymentReceiver(local.fullTag, master)
    receiver.delayedCMDWorker.unsubscribeCurrentWork
    commands = Vector.empty

    withChainTip(enoughBlocksLeft, old) {
      // A wallet is back on its chain after many hours, a new tip is known first and a block count is set right after that
      // A payment which is looked at in between must not take a time of a new tip for a time of an old block count: its HTLC would look far from an expiry
      LNParams.blockTip.set(tooFewBlocksLeft -> timeOfTip(fresh))
      receiver doProcess InFlightPayments(out = Map.empty, in = Map(local.fullTag -> List(local)))
      assertEquals(Vector.empty, commands)

      LNParams.blockCount.set(tooFewBlocksLeft)
      receiver doProcess InFlightPayments(out = Map.empty, in = Map(local.fullTag -> List(local)))
      assertEquals(Vector("fail"), commands)
    }
  }

  // A payment which is held until a user accepts it, all its HTLCs are here and a user is asked: a receiver is notified as a channel master does that
  def heldPayment: IncomingPaymentReceiver = {
    var receiver: IncomingPaymentReceiver = null
    val heldBag = new MemoryPaymentBag { override def getPaymentInfo(paymentHash: ByteVector32): Try[PaymentInfo] = Success(info.modify(_.description.holdPeriodSec) setTo Some(600L)) }
    val heldMaster = new ChannelMaster(heldBag, new MemoryChannelBag, null, null) { override def notifyResolvers: Unit = receiver doProcess InFlightPayments(out = Map.empty, in = Map(local.fullTag -> List(local))) }

    heldMaster.sendTo = master.sendTo
    receiver = new IncomingPaymentReceiver(local.fullTag, heldMaster)
    withChainTip(enoughBlocksLeft)(heldMaster.notifyResolvers)
    receiver.delayedCMDWorker.unsubscribeCurrentWork
    assertEquals(Vector.empty, commands)
    assertTrue(receiver.isHolding)
    receiver
  }

  @Test
  def heldPaymentIsCheckedOnceAgainWhenUserAcceptsIt: Unit = {
    withChainTip(enoughBlocksLeft)(heldPayment doProcess IncomingPaymentProcessor.CMDReleaseHold)
    assertEquals(Vector("fulfill"), commands)
    commands = Vector.empty

    // A wallet is cut off its chain while a user thinks, so a tip is too old by the time a payment is accepted: a preimage is not revealed until a fresh tip tells that an HTLC is still far from its expiry
    val waiting = heldPayment
    withChainTip(enoughBlocksLeft, old)(waiting doProcess IncomingPaymentProcessor.CMDReleaseHold)
    assertEquals(IncomingPaymentProcessor.RECEIVING, waiting.state)
    assertEquals(Vector.empty, commands)

    withChainTip(enoughBlocksLeft)(waiting doProcess InFlightPayments(out = Map.empty, in = Map(local.fullTag -> List(local))))
    assertEquals(Vector("fulfill"), commands)
    commands = Vector.empty

    // An HTLC is about to expire by the time a payment is accepted: it is failed, a peer could take it back on chain while it has its preimage otherwise
    withChainTip(tooFewBlocksLeft)(heldPayment doProcess IncomingPaymentProcessor.CMDReleaseHold)
    assertEquals(Vector("fail"), commands)
  }

  @Test
  def ageOfChainTipMattersOnMainnetOnly: Unit = {
    val receiver = new IncomingPaymentReceiver(local.fullTag, master)
    receiver.delayedCMDWorker.unsubscribeCurrentWork
    commands = Vector.empty

    // Blocks of a test chain come whenever they are made
    withChainTip(enoughBlocksLeft, old, Block.RegtestGenesisBlock.hash) {
      receiver doProcess InFlightPayments(out = Map.empty, in = Map(local.fullTag -> List(local)))
    }

    assertEquals(Vector("fulfill"), commands)
  }

  @Test
  def newChainTipNotifiesPaymentsInThreadOfChannels: Unit = {
    var threads = Vector.empty[Thread]
    val notified = new ChannelMaster(payBag, new MemoryChannelBag, null, null) { override def notifyResolvers: Unit = threads :+= Thread.currentThread }
    // A payment which waits for a chain tip is not told about it by a channel: it may be offline, or have nothing to say
    notified.onChainTipKnown

    val channelThread = Await.result(Future(Thread.currentThread)(Channel.channelContext), 10.seconds)
    assertEquals(Vector(channelThread), threads)
  }

  @Test
  def paymentIsNotRelayedWhileChainTipIsUnknown: Unit = {
    // A next node is asked to get an HTLC which expires at a block 499000, an incoming HTLC expires at a block 500000
    val inner = PaymentOnion.createNodeRelayPayload(theirAdd.amountMsat - MilliSatoshi(1000000L), CltvExpiry(499000L), fixture.key(60).publicKey)
    val trampoline = ReasonableTrampoline(IncomingPaymentPacket.NodeRelayPacket(theirAdd, local.packet.payload, inner, theirAdd.onionRoutingPacket), fixture.key(50))
    val inFlight = InFlightPayments(out = Map.empty, in = Map(trampoline.fullTag -> List(trampoline)))
    val relayer = new TrampolinePaymentRelayer(trampoline.fullTag, master)
    relayer.delayedCMDWorker.unsubscribeCurrentWork

    // An outgoing HTLC may have expired already and there is no way to tell: nothing is relayed, a payment waits for a chain tip
    withChainTip(blockCount = 0L)(relayer doProcess inFlight)
    assertEquals(IncomingPaymentProcessor.RECEIVING, relayer.state)
    assertEquals(Vector.empty, commands)

    // A tip which is too old says as little, even though an outgoing HTLC is fine at its block count
    withChainTip(blockCount = 498000L, tipAge = old)(relayer doProcess inFlight)
    assertEquals(IncomingPaymentProcessor.RECEIVING, relayer.state)
    assertEquals(Vector.empty, commands)

    // It has expired indeed
    withChainTip(blockCount = 499500L)(relayer doProcess inFlight)
    assertEquals(TrampolineAborted(TrampolineExpiryTooSoon, trampoline.fullTag), relayer.data)
    assertEquals(Vector("fail"), commands)
  }
}
