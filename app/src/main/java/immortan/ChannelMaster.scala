package immortan

import java.util.concurrent.atomic.AtomicLong

import com.google.common.cache.LoadingCache
import fr.acinq.bitcoin.{ByteVector32, Transaction}
import fr.acinq.bitcoin.Crypto.{PrivateKey, PublicKey}
import fr.acinq.eclair._
import fr.acinq.eclair.blockchain.{BroadcastResult, TxConfirmedAt}
import fr.acinq.eclair.channel._
import fr.acinq.eclair.payment.Bolt11Invoice.ExtraHop
import fr.acinq.eclair.payment.{IncomingPaymentPacket, Bolt11Invoice}
import fr.acinq.eclair.transactions.{LocalFulfill, RemoteFulfill, RemoteReject}
import fr.acinq.eclair.wire._
import immortan.Channel._
import immortan.ChannelListener.{Malfunction, Transition}
import immortan.ChannelMaster._
import immortan.crypto.CanBeShutDown
import immortan.crypto.Tools._
import immortan.fsm.OutgoingPaymentMaster.CMDChanGotOnline
import immortan.fsm._
import immortan.utils.{PaymentRequestExt, Rx}
import rx.lang.scala.Subject

import scala.collection.concurrent.TrieMap
import scala.collection.mutable
import scala.concurrent.Future
import scala.concurrent.duration._
import scala.util.Try


object ChannelMaster {
  type PreimageTry = Try[ByteVector32]
  type PaymentInfoTry = Try[PaymentInfo]
  type RevealedLocalFulfills = Iterable[LocalFulfill]
  type TxConfirmedAtOpt = Option[TxConfirmedAt]

  type OutgoingAdds = Iterable[UpdateAddHtlc]

  // A payment is taken as paid and its preimage is revealed by a sum of its parts, so a part in a closed channel is counted only if that channel can still take it on chain
  def canCollect(add: UpdateAddHtlc)(chan: Channel): Boolean = chan.data match {
    case closing: DATA_CLOSING => Helpers.Closing.collectibleIncomingHtlcs(closing).contains(add)
    case _ => true
  }
  type ReasonableResolutions = Iterable[ReasonableResolution]
  type ReasonableTrampolines = Iterable[ReasonableTrampoline]
  type ReasonableLocals = Iterable[ReasonableLocal]

  final val updateCounter = new AtomicLong(0)
  final val stateUpdateStream: Subject[Long] = Subject[Long]
  final val statusUpdateStream: Subject[Long] = Subject[Long]

  final val payMarketDbStream: Subject[Long] = Subject[Long]
  final val paymentDbStream: Subject[Long] = Subject[Long]
  final val relayDbStream: Subject[Long] = Subject[Long]
  final val txDbStream: Subject[Long] = Subject[Long]

  def next(stream: Subject[Long] = null): Unit = stream.onNext(updateCounter.incrementAndGet)
  final val inFinalized: Subject[IncomingProcessorData] = Subject[IncomingProcessorData]

  final val NO_PREIMAGE = ByteVector32.One
  final val NO_SECRET = ByteVector32.Zeroes

  // Bound retries until a channel reestablishes successfully.
  final val REESTABLISH_TIMEOUT = 60.seconds
  final val MAX_FORCED_RECONNECTS = 3
  final val RECONNECT_DELAY = 5.seconds

  def dangerousHCRevealed(allRevealed: Map[ByteVector32, RevealedLocalFulfills], tip: Long, hash: ByteVector32): Iterable[LocalFulfill] = {
    // Of all incoming payments inside of HCs for which we have revealed a preimage, find those which are dangerously close to expiration, but not expired yet, but not hopelessly close
    allRevealed.getOrElse(hash, Iterable.empty).filter(tip >= _.theirAdd.cltvExpiry.underlying - LNParams.hcFulfillSafetyBlocks).filter(tip <= _.theirAdd.cltvExpiry.underlying - 3)
  }
}

case class InFlightPayments(out: Map[FullPaymentTag, OutgoingAdds], in: Map[FullPaymentTag, ReasonableResolutions] = Map.empty) {
  // Incoming HTLC tag is extracted from onion, corresponsing outgoing HTLC tag is stored in TLV, this way in/out can be linked
  val allTags: Set[FullPaymentTag] = out.keySet ++ in.keySet
}

//trait ExternalPaymentListener {
//  def onPaymentRequest(description: String, invoice: PaymentRequest): Unit = none
//}

class ChannelMaster(val payBag: PaymentBag, val chanBag: ChannelBag, val dataBag: DataBag, val pf: PathFinder) extends ChannelListener with ConnectionListener with CanBeShutDown { me =>
  val initResolveMemo: LoadingCache[UpdateAddHtlcExt, IncomingResolution] = memoize(initResolve)
  val getPreimageMemo: LoadingCache[ByteVector32, PreimageTry] = memoize(payBag.getPreimage)
  val opm: OutgoingPaymentMaster = new OutgoingPaymentMaster(me)

  val reconnectScheduled: TrieMap[PublicKey, Boolean] = TrieMap.empty
  val reestablishWaitSince: TrieMap[ByteVector32, Long] = TrieMap.empty
  val forcedReconnects: TrieMap[ByteVector32, Int] = TrieMap.empty
  @volatile private var shuttingDown = false

  protected def scheduleConnectionTask(delay: FiniteDuration)(action: => Unit): Unit =
    Rx.ioQueue.delay(delay).foreach(_ => if (!shuttingDown) action, none)

  val localPaymentListeners: mutable.Set[OutgoingPaymentListener] = {
    val defListener: OutgoingPaymentListener = new OutgoingPaymentListener {
      override def wholePaymentSucceeded(data: OutgoingPaymentSenderData): Unit =
        opm process RemoveSenderFSM(data.cmd.fullTag)

      override def wholePaymentFailed(data: OutgoingPaymentSenderData): Unit = chanBag.db txWrap {
        // This method gets called after NO payment parts are left in system, irregardless of restarts
        dataBag.putReport(data.cmd.fullTag.paymentHash, data.failuresAsString)
        payBag.updAbortedOutgoing(data.cmd.fullTag.paymentHash)
        opm process RemoveSenderFSM(data.cmd.fullTag)
      }

      override def gotFirstPreimage(data: OutgoingPaymentSenderData, fulfill: RemoteFulfill): Unit = chanBag.db txWrap {
        // Note that this method MAY get called multiple times for multipart payments if fulfills happen between restarts
        payBag.getPaymentInfo(fulfill.ourAdd.paymentHash).filter(_.status != PaymentStatus.SUCCEEDED).foreach { paymentInfo =>
          // Persist payment metadata if this is ACTUALLY the first preimage (otherwise payment would be marked as successful)
          payBag.addSearchablePayment(paymentInfo.description.queryText, fulfill.ourAdd.paymentHash)
          payBag.updOkOutgoing(fulfill.ourAdd.paymentHash, fulfill.theirPreimage, data.usedFee)

          if (data.inFlightParts.nonEmpty) {
            // Sender FSM won't have in-flight parts after restart
            dataBag.putReport(fulfill.ourAdd.paymentHash, data.usedRoutesAsString)
            // We only increment scores for normal channels, never for HCs
            data.successfulUpdates.foreach(pf.normalBag.incrementScore)
          }
        }

        payBag.setPreimage(fulfill.ourAdd.paymentHash, fulfill.theirPreimage)
        getPreimageMemo.invalidate(fulfill.ourAdd.paymentHash)
      }
    }

    // Mutable set so can be extended
    mutable.Set(defListener)
  }

  // Here the requests from HC channels are pumped to UI
//  var externalPaymentRequestListeners: mutable.Set[ExternalPaymentListener] = {
//    mutable.Set()
//  }

  var all = Map.empty[ByteVector32, Channel]

  var inProcessors = Map.empty[FullPaymentTag, IncomingPaymentProcessor]

  var sendTo: (Any, ByteVector32) => Unit = (change, channelId) => all.get(channelId).foreach(_ process change)

  private def defineResolution(secret: PrivateKey, pkt: IncomingPaymentPacket): IncomingResolution = pkt match {
    case packet: IncomingPaymentPacket.FinalPacket if packet.payload.paymentSecret != NO_SECRET => ReasonableLocal(packet, secret)
    case packet: IncomingPaymentPacket.NodeRelayPacket if packet.outerPayload.paymentSecret != NO_SECRET => ReasonableTrampoline(packet, secret)
    case packet: IncomingPaymentPacket.ChannelRelayPacket => CMD_FAIL_HTLC(IncorrectOrUnknownPaymentDetails(packet.add.amountMsat, LNParams.blockCount.get).asRight, secret, packet.add)
    case packet: IncomingPaymentPacket.NodeRelayPacket => CMD_FAIL_HTLC(IncorrectOrUnknownPaymentDetails(packet.add.amountMsat, LNParams.blockCount.get).asRight, secret, packet.add)
    case packet: IncomingPaymentPacket.FinalPacket => CMD_FAIL_HTLC(IncorrectOrUnknownPaymentDetails(packet.add.amountMsat, LNParams.blockCount.get).asRight, secret, packet.add)
  }

  def initResolve(ext: UpdateAddHtlcExt): IncomingResolution =
    IncomingPaymentPacket.decrypt(ext.theirAdd, ext.remoteInfo.nodeSpecificPrivKey) match {
      // Attempt to decrypt an onion with our peer-specific nodeId, this would be a routed payment
      // If fails with BadOnion: get all waiting incoming secrets and try to find a matching one

      case Left(routed: BadOnion) =>
        val ephemeralKeys = payBag.listPendingSecrets.map(LNParams.secret.keys.fakeInvoiceKey).toList
        val decryptionResults = for (ephemeralKey <- ephemeralKeys) yield IncomingPaymentPacket.decrypt(ext.theirAdd, ephemeralKey)
        val goodResultFirst = decryptionResults.zip(ephemeralKeys) sortBy { case (res, _) if res.isRight => 0 case _ => 1 }

        goodResultFirst.headOption.map {
          case (Right(packet), secret) => defineResolution(secret, packet)
          case (Left(fail: BadOnion), _) => CMD_FAIL_MALFORMED_HTLC(fail.onionHash, fail.code, ext.theirAdd)
          case (Left(onionFail), secret) => CMD_FAIL_HTLC(Right(onionFail), secret, ext.theirAdd)
        } getOrElse CMD_FAIL_MALFORMED_HTLC(routed.onionHash, routed.code, ext.theirAdd)

      case Left(onionFail) => CMD_FAIL_HTLC(Right(onionFail), ext.remoteInfo.nodeSpecificPrivKey, ext.theirAdd)
      case Right(packet) => defineResolution(ext.remoteInfo.nodeSpecificPrivKey, packet)
    }

  def finalizeIncoming(data: IncomingProcessorData): Unit = {
    // Let subscribers know after no incoming payment parts are left
    // payment itself may be fulfilled with preimage revealed or failed
    inProcessors -= data.fullTag
    inFinalized.onNext(data)
  }

  // CONNECTION LISTENER

  // CommsTower sends this once per connection, channels send channel_reestablish again and their wait for an answer starts again
  override def onOperational(worker: CommsTower.Worker, theirInit: Init): Unit = {
    val chans = allFromNode(worker.info.nodeId)
    val connectedAt = System.currentTimeMillis
    chans.foreach(cnc => reestablishWaitSince(cnc.commits.channelId) = connectedAt)
    chans.foreach(_.chan process CMD_SOCKET_ONLINE)
    // New blocks can be minutes apart. A handshake timeout must run even when the chain tip does not change.
    scheduleConnectionTask(REESTABLISH_TIMEOUT) {
      if (CommsTower.workers.get(worker.pair).contains(worker)) allFromNode(worker.info.nodeId).foreach(reconnectIfReestablishUnanswered)
    }
  }

  override def onMessage(worker: CommsTower.Worker, message: LightningMessage): Unit = message match {
    case msg: ChannelUpdate => allFromNode(worker.info.nodeId).foreach(_.chan process msg)
    // An id of a channel is not a secret: a channel only gets messages of its own peer, another peer could close or freeze it otherwise
    case msg: HasChannelId => allFromNode(worker.info.nodeId).filter(_.commits.channelId == msg.channelId).foreach(_.chan process msg)
    case _ => // Do nothing
  }

  override def onHostedMessage(worker: CommsTower.Worker, message: HostedChannelMessage): Unit = message match {
    case msg: HostedChannelBranding => dataBag.putBranding(worker.info.nodeId, msg)
    case _ => hostedFromNode(worker.info.nodeId).foreach(_ process message)
  }

  override def onDisconnect(worker: CommsTower.Worker): Unit = {
    allFromNode(worker.info.nodeId).foreach(_.chan process CMD_SOCKET_OFFLINE)
    opm process TrampolinePeerDisconnected(worker.info.nodeId)
    scheduleReconnect(worker.info.nodeId)
  }

  // Keep retries prompt after a network outage, with one pending timer per peer.
  def scheduleReconnect(nodeId: PublicKey): Unit = if (reconnectScheduled.putIfAbsent(nodeId, true).isEmpty) {
    scheduleConnectionTask(RECONNECT_DELAY) {
      reconnectScheduled -= nodeId
      initConnect
    }
  }

  // CHANNEL MANAGEMENT

  // A given tx is sent only after channels whose funding tx it cancels have stored that, `lostTxids` are txs which can not be confirmed together with it
  def cancelFunding(cancelTx: Transaction, lostTxids: Set[ByteVector32])(broadcast: => Future[BroadcastResult]): Future[BroadcastResult] = {
    // A tx which cancels a funding tx may be replaced too, for example by one with a higher fee: a channel must know each of them
    def isCancelled(chan: Channel): Boolean = chan.data match {
      case wait: DATA_WAIT_FOR_FUNDING_CONFIRMED => (wait.commitments.commitInput.outPoint.txid :: wait.cancelTxs.map(_.txid)).exists(lostTxids.contains)
      case _ => false
    }

    Future(for (chan <- all.values if isCancelled(chan)) chan doProcess CMD_CANCEL_FUNDING(cancelTx)).flatMap(_ => broadcast).map { result =>
      // If it is not known whether a tx is sent then it may be confirmed
      result match { case BroadcastResult.NotSent | _: BroadcastResult.ExplicitRejected => keepFunding(cancelTx) case _ => }
      result
    }
  }

  // This tx is not sent, so a funding tx may still be confirmed
  def keepFunding(cancelTx: Transaction): Unit = for (chan <- allNormal) chan process CMD_KEEP_FUNDING(cancelTx)

  override def becomeShutDown: Unit = {
    shuttingDown = true
    // Outgoing FSMs won't receive anything without channel listeners
    for (channel <- all.values) channel.listeners = Set.empty
    for (fsm <- inProcessors.values) fsm.becomeShutDown
    for (sub <- pf.subscription) sub.unsubscribe
    pf.listeners = Set.empty
  }

  def initConnect: Unit =
    all.values.flatMap(Channel.chanAndCommitsOpt).foreach { cnc =>
      // Connect to all peers with channels, including CLOSED ones
      if (!reconnectScheduled.contains(cnc.commits.remoteInfo.nodeId)) CommsTower.listenNative(Set(me), cnc.commits.remoteInfo)
      reconnectIfReestablishUnanswered(cnc)
    }

  // BOLT 2 allows a new channel_reestablish only after a reconnect, so a peer which does not answer ours gets a new connection
  def reconnectIfReestablishUnanswered(cnc: ChanAndCommits): Unit = {
    val channelId = cnc.commits.channelId
    val liveWorker = CommsTower.workers.get(cnc.commits.remoteInfo.nodeSpecificPair).filter(_.theirInit.isDefined)
    val waitsForReestablish = liveWorker.isDefined && cnc.chan.state == SLEEPING && cnc.commits.isInstanceOf[NormalCommits]

    if (!waitsForReestablish) reestablishWaitSince -= channelId else {
      val waitMillis = System.currentTimeMillis - reestablishWaitSince.getOrElseUpdate(channelId, System.currentTimeMillis)
      val attempts = forcedReconnects.getOrElse(channelId, 0)

      if (waitMillis >= REESTABLISH_TIMEOUT.toMillis && attempts < MAX_FORCED_RECONNECTS) {
        LNParams.logBag.put(s"channel-reestablish-timeout ${cnc.commits.remoteInfo.nodeId}", s"channel=$channelId attempt=${attempts + 1}")
        forcedReconnects(channelId) = attempts + 1
        reestablishWaitSince -= channelId
        liveWorker.foreach(_.disconnect)
      }
    }
  }

  // Marks as failed those payments which did not make it into channels before an app has been restarted
  // A payment whose preimage is stored is marked as sent: an app was stopped once a channel has resolved its HTLC and before that payment was told, a fee which it has paid is not known any more
  def markAsFailed(paymentInfos: Iterable[PaymentInfo], inFlightOutgoing: Map[FullPaymentTag, OutgoingAdds] = Map.empty): Unit = paymentInfos
    .filter(outgoingPayInfo => !outgoingPayInfo.isIncoming && outgoingPayInfo.status == PaymentStatus.PENDING)
    .filter(info => info.fullTag.tag == PaymentTagTlv.LOCALLY_SENT && !inFlightOutgoing.contains(info.fullTag))
    .foreach { info =>
      getPreimageMemo.get(info.paymentHash).toOption match {
        case None => payBag.updAbortedOutgoing(info.paymentHash)
        case Some(preimage) =>
          payBag.addSearchablePayment(info.description.queryText, info.paymentHash)
          payBag.updOkOutgoing(info.paymentHash, preimage, info.fee)
      }
    }

  def allInChannelOutgoing: Map[FullPaymentTag, OutgoingAdds] = all.values.flatMap(Channel.chanAndCommitsOpt).flatMap(_.commits.allOutgoing).groupBy(_.fullTag)

  def allWithCommits: Map[ByteVector32, ChanAndCommits] = all.flatMap { case (i, c) => Channel.chanAndCommitsOpt(c).map((i, _)) }
  def allBtc: Map[ByteVector32, (Channel, NormalCommits)] = allWithCommits.collect { case (i, ChanAndCommits(c, hc: NormalCommits)) => i -> (c, hc) }
  def allHosted: Map[ByteVector32, (Channel, HostedCommits)] = allWithCommits.collect { case (i, ChanAndCommits(c, hc: HostedCommits)) => i -> (c, hc) }
  def allHostedCommits: Iterable[HostedCommits] = all.values.flatMap(Channel.chanAndCommitsOpt).collect { case ChanAndCommits(_, commits: HostedCommits) => commits }

  def fiatUsd: Map[ByteVector32, (Channel, HostedCommits)] = hostedByTicker(Ticker.USD_TICKER)
  def fiatEur: Map[ByteVector32, (Channel, HostedCommits)] = hostedByTicker(Ticker.EUR_TICKER)

  def hostedByTicker(ticker: Ticker): Map[ByteVector32, (Channel, HostedCommits)] = allHosted.filter { case (_, (_, commits)) => commits.lastCrossSignedState.initHostedChannel.ticker == ticker }

  def allFromNode(nodeId: PublicKey): Iterable[ChanAndCommits] = all.values.flatMap(Channel.chanAndCommitsOpt).filter(_.commits.remoteInfo.nodeId == nodeId)

  def hostedFromNode(nodeId: PublicKey): Option[ChannelHosted] = allFromNode(nodeId).collectFirst { case ChanAndCommits(chan: ChannelHosted, _) => chan }

  def allNormal: Iterable[ChannelNormal] = all.values.collect { case chan: ChannelNormal => chan }

  def delayedRefunds: DelayedRefunds = {
    val commitsPublished = all.values.map(_.data).flatMap { case close: DATA_CLOSING => close.forceCloseCommitPublished case _ => None }
    val spentParents = commitsPublished.flatMap(_.irrevocablySpent.values).map(confirmedAt => confirmedAt.tx.txid -> confirmedAt).toMap

    val result = for {
      delayedTx <- commitsPublished.flatMap(_.delayedRefundsLeft)
      parentTxid <- delayedTx.txIn.map(_.outPoint.txid)
      parentHeight = spentParents.get(parentTxid)
    } yield (delayedTx, parentHeight)
    DelayedRefunds(result.toMap)
  }

  // RECEIVE/SEND UTILITIES

  // It is correct to only use availableForReceive for both HC/NC and not take their maxHtlcValueInFlightMsat into account because:
  // - in NC case we always set local NC.maxHtlcValueInFlightMsat to channel capacity so NC.availableForReceive is always less than NC.maxHtlcValueInFlightMsat
  // - in HC case we don't have local HC.maxHtlcValueInFlightMsat at all and only look at HC.availableForReceive

  def operationalCncs(chans: Iterable[Channel] = Nil): Seq[ChanAndCommits] = chans.filter(Channel.isOperational).flatMap(Channel.chanAndCommitsOpt).toList

  def channelsContainHtlc: Boolean = operationalCncs(all.values).exists(cnc => cnc.commits.allOutgoing.nonEmpty || cnc.commits.crossSignedIncoming.nonEmpty)

  def sortedReceivable(chans: Iterable[Channel] = Nil): Seq[ChanAndCommits] = operationalCncs(chans).filter(_.commits.updateOpt.isDefined).sortBy(_.commits.availableForReceive)
  def sortedSendable(chans: Iterable[Channel] = Nil): Seq[ChanAndCommits] = operationalCncs(chans).filter(_.commits.updateOpt.isDefined).sortBy(_.commits.availableForSend)

  def maxReceivable(sorted: Seq[ChanAndCommits] = Nil): Option[CommitsAndMax] = {
    // Example: we have (5, 50, 60, 100) chans -> (50, 60, 100), receivable = 50*3 = 150, #channels = 3
    // Example: we have (25, 50, 60, 100) chans -> (25, 50, 60, 100), receivable = 50*3 = 150 (because 50*3 > 25*4), but #channels = 4
    val withoutSmall = sorted.dropWhile(_.commits.availableForReceive * sorted.size < sorted.last.commits.availableForReceive).takeRight(4)
    val candidates = for (cs <- withoutSmall.indices map withoutSmall.drop) yield cs.head.commits.availableForReceive * cs.size
    if (candidates.isEmpty) None else CommitsAndMax(sorted.takeRight(4), candidates.max).asSome
  }

  def maxSendable(chans: Iterable[Channel] = Nil): MilliSatoshi = {
    val inPrincipleUsableChans = chans.filter(Channel.isOperational)
    val sendableNoFee = opm.getSendable(inPrincipleUsableChans, maxFee = 0L.msat).values.sum
    val fee = LNParams.maxOffChainFeeAboveRatio.max(sendableNoFee * LNParams.maxOffChainFeeRatio)
    0L.msat.max(sendableNoFee - fee)
  }

  def feeReserve(amount: MilliSatoshi): MilliSatoshi = {
    val maxPossibleFee = amount * LNParams.maxOffChainFeeRatio
    if (maxPossibleFee > LNParams.maxOffChainFeeAboveRatio) maxPossibleFee
    else LNParams.maxOffChainFeeAboveRatio
  }

  // Supply relative cltv expiry in case if we initiate a payment when chain tip is not yet known
  // An assumption is that toSend is at most maxSendable so max theoretically possible off-chain fee is already counted in
  def makeSendCmd(prExt: PaymentRequestExt, allowedChans: Seq[Channel], feeReserve: MilliSatoshi, toSend: MilliSatoshi): SendMultiPart = {
    val fullTag = FullPaymentTag(prExt.pr.paymentHash, prExt.pr.paymentSecret.get, PaymentTagTlv.LOCALLY_SENT)
    val chainExpiry = Right(prExt.pr.minFinalCltvExpiryDelta getOrElse LNParams.minInvoiceExpiryDelta)
    val splitInfo = SplitInfo(totalSum = 0L.msat, myPart = toSend)

    SendMultiPart(fullTag, chainExpiry, splitInfo, LNParams.routerConf, prExt.pr.nodeId, expectedRouteFees = None,
      prExt.pr.paymentMetadata, feeReserve, allowedChans, fullTag.paymentSecret, prExt.extraEdges)
  }

  def makePrExt(toReceive: MilliSatoshi, description: PaymentDescription, allowedChans: Seq[ChanAndCommits], hash: ByteVector32, secret: ByteVector32, node_key: PrivateKey): PaymentRequestExt = {
    val hops = allowedChans.map(_.commits.updateOpt).zip(allowedChans).collect {
      case Some(usableUpdate) ~ ChanAndCommits(_, commits: NormalCommits) =>
        // Prefer the peer's alias SCID (option_scid_alias) so their ChannelRelayer can forward incoming HTLCs
        val scid = commits.remoteAlias.getOrElse(usableUpdate.shortChannelId)
        ExtraHop(commits.remoteInfo.nodeId, scid, usableUpdate.feeBaseMsat, usableUpdate.feeProportionalMillionths, usableUpdate.cltvExpiryDelta) :: Nil
      case Some(usableUpdate) ~ ChanAndCommits(_, commits) =>
        usableUpdate.extraHop(commits.remoteInfo.nodeId) :: Nil
    }
    val pr = Bolt11Invoice(LNParams.chainHash, Some(toReceive), hash, secret, node_key, description.invoiceText, LNParams.incomingFinalCltvExpiry, hops.toList)
    PaymentRequestExt.from(pr)
  }

  def checkIfSendable(paymentHash: ByteVector32): Option[Int] = {
    val isActive = opm.data.payments.values.exists(fsm => fsm.fullTag.tag == PaymentTagTlv.LOCALLY_SENT && fsm.fullTag.paymentHash == paymentHash)
    if (isActive) Some(PaymentInfo.NOT_SENDABLE_IN_FLIGHT) else if (getPreimageMemo.get(paymentHash).isSuccess) Some(PaymentInfo.NOT_SENDABLE_SUCCESS) else None
  }

  def localSend(cmd: SendMultiPart): Unit = {
    // Prepare sender FSM and fetch expected fees for payment
    // these fees will be replied back to FSM for trampoline sends
    opm process CreateSenderFSM(localPaymentListeners, cmd.fullTag)
    pf process PathFinder.GetExpectedPaymentFees(opm, cmd)
  }

  // These are executed in Channel context

  override def onException: PartialFunction[Malfunction, Unit] = {
    case (error: RemoteErrorException, _, data: HasNormalCommitments) =>
      LNParams.logBag.put(s"channel-remote-error ${data.commitments.remoteInfo.nodeId}", error.details)

    case (error: ExpiredHtlcInNormalChannel, chan: ChannelNormal, _: HasNormalCommitments) =>
      LNParams.logBag.put("channel-force-close-expired-htlc", error.stackTraceAsString)
      chan doProcess CMD_CLOSE(scriptPubKey = None, force = true)

    case (error: ChannelTransitionFail, chan: ChannelNormal, _: HasNormalCommitments) =>
      LNParams.logBag.put("channel-force-close-error", error.stackTraceAsString)
      chan doProcess CMD_CLOSE(scriptPubKey = None, force = true)

    case (error: ChannelTransitionFail, chan: ChannelHosted, hc: HostedCommits) =>
      LNParams.logBag.put("hosted-channel-suspend", error.stackTraceAsString)
      chan.localSuspend(hc, ErrorCodes.ERR_HOSTED_MANUAL_SUSPEND)

    case (error, _, _: DATA_WAIT_FOR_FUNDING_CONFIRMED | _: DATA_WAIT_FOR_FUNDING_LOCKED) =>
      LNParams.logBag.put("channel-waiting-error", error.stackTraceAsString)
  }

  override def onBecome: PartialFunction[Transition, Unit] = {
    case (_, _, nextNc: DATA_NORMAL, _, _) if nextNc.localShutdown.nonEmpty => next(stateUpdateStream)
    case (_, _: DATA_NORMAL, _: DATA_NEGOTIATING, _, _) => next(stateUpdateStream)
    case (_, _, _, prev, CLOSING) if prev != CLOSING => next(stateUpdateStream)
    case (_, prev: DATA_WAIT_FOR_FUNDING_CONFIRMED, wait: DATA_WAIT_FOR_FUNDING_CONFIRMED, _, _) if prev.cancelTxs != wait.cancelTxs => next(stateUpdateStream)

    case (_, prevHc: HostedCommits, nextHc: HostedCommits, _, _)
      if prevHc.error.isEmpty && nextHc.error.nonEmpty =>
      // Previously operational HC got suspended
      next(stateUpdateStream)

    case (_, prevHc: HostedCommits, nextHc: HostedCommits, _, _)
      if prevHc.error.nonEmpty && nextHc.error.isEmpty =>
      // Previously suspended HC got operational
      opm process CMDChanGotOnline
      next(stateUpdateStream)

    case (_, _, _, prev, SLEEPING) if prev != SLEEPING =>
      // Channel which was not SLEEPING became SLEEPING
      next(statusUpdateStream)

    case (chan, _, _, prev, OPEN) if prev != OPEN =>
      Channel.chanAndCommitsOpt(chan).foreach { cnc =>
        reestablishWaitSince -= cnc.commits.channelId
        forcedReconnects -= cnc.commits.channelId
      }
      // Channel which was not OPEN became operational and OPEN
      // We may get here after getting fresh feerates so check again
      chan process CMD_CHECK_FEERATE
      opm process CMDChanGotOnline
      next(statusUpdateStream)
  }

  // Used to notify about an existance of preimage BEFORE new state is committed in origin channel
  // should always be followed by real or simulated state update to let incoming FSMs finalize properly
  override def fulfillReceived(fulfill: RemoteFulfill): Unit = {
    // A payment is told about a preimage in a task which is run later, and a channel may store a state which has no HTLC of this preimage before that
    // So a preimage is stored right here: it is a proof of a payment which we send and the only way to get funds back for a payment which we relay
    payBag.setPreimage(fulfill.ourAdd.paymentHash, fulfill.theirPreimage)
    getPreimageMemo.invalidate(fulfill.ourAdd.paymentHash)
    opm process fulfill
  }

  // Used to notify about outgoing adds which can not be committed, or not committed any more
  // also contains invariants which instruct outgoing FSM to abort a payment right away
  override def addRejectedLocally(reason: LocalReject): Unit = opm process reason

  // Used to notify about outgoing adds which were failed by peer AFTER new state is committed in origin channel
  // this means it's safe to retry amounts from these failed payments, there will be no cross-signed duplicates
  override def addRejectedRemotely(reason: RemoteReject): Unit = opm process reason

  // An onion which was fine may not be readable later: it is read with a key of an invoice, and an invoice may be paid, too old or not on this device by then
  // A preimage is all that is needed to fulfill an HTLC, so an HTLC whose onion can not be read is not failed if its preimage is known
  // And it is not failed while a payment which we relay is with a next node: a preimage may still come from there
  // An onion which is read and is not valid was never fine, so its HTLC was never taken: it is failed as its onion says
  def finalResolve(resolve: FinalResolution, bag: InFlightPayments): Option[FinalResolution] = resolve match {
    case unreadable: CMD_FAIL_MALFORMED_HTLC => getPreimageMemo.get(unreadable.theirAdd.paymentHash).toOption match {
      case None if isRelayedFurther(unreadable.theirAdd, bag) => None
      case Some(preimage) => CMD_FULFILL_HTLC(preimage, unreadable.theirAdd).asSome
      case None => unreadable.asSome
    }

    case _ => resolve.asSome
  }

  // Anyone can send an HTLC with a payment hash of a payment which we relay, and a peer closes a channel once an HTLC which we keep expires
  // So an HTLC is kept only if it leaves as many blocks after an HTLC which we have sent as an incoming HTLC of a relayed payment does: it is resolved long before its expiry then
  def isRelayedFurther(theirAdd: UpdateAddHtlc, bag: InFlightPayments): Boolean = bag.out.exists { case (tag, ourAdds) =>
    val isEarlyEnough = ourAdds.exists(ourAdd => theirAdd.cltvExpiry.underlying - ourAdd.cltvExpiry.underlying >= LNParams.ourRoutingCltvExpiryDelta.underlying)
    PaymentTagTlv.TRAMPLOINE_ROUTED == tag.tag && tag.paymentHash == theirAdd.paymentHash && isEarlyEnough
  }

  override def notifyResolvers: Unit = {
    // Used to notify FSMs that we have cross-signed incoming HTLCs which FSMs may somehow act upon
    val allIns = all.values.flatMap(Channel.chanAndCommitsOpt).flatMap(_.commits.crossSignedIncoming).map(initResolveMemo.get)
    val reasonableIncoming = allIns.collect { case resolution: ReasonableResolution => resolution }.groupBy(_.fullTag)
    val inFlightsBag = InFlightPayments(allInChannelOutgoing, reasonableIncoming)

    inFlightsBag.allTags.collect {
      case fullTag if PaymentTagTlv.TRAMPLOINE_ROUTED == fullTag.tag && !inProcessors.contains(fullTag) => inProcessors += new TrampolinePaymentRelayer(fullTag, me).tuple
      case fullTag if PaymentTagTlv.FINAL_INCOMING == fullTag.tag && !inProcessors.contains(fullTag) => inProcessors += new IncomingPaymentReceiver(fullTag, me).tuple
      case fullTag if PaymentTagTlv.LOCALLY_SENT == fullTag.tag => opm process CreateSenderFSM(localPaymentListeners, fullTag)
    }

    // A preimage is stored before a payment is told about it, and an app may be stopped in between: a peer does not send its fulfill once again then, so a payment is told here
    for (ourAdd <- inFlightsBag.out.values.flatten; preimage <- getPreimageMemo.get(ourAdd.paymentHash).toOption) opm process RemoteFulfill(ourAdd, preimage)
    // First, fail invalid and malformed incoming HTLCs right away
    allIns.foreach { case resolve: FinalResolution => finalResolve(resolve, inFlightsBag).foreach(sendTo(_, resolve.theirAdd.channelId)) case _ => }
    // FSM exists because there were related HTLCs, none may be left now: this change is used by existing FSMs to finalize
    for (incomingFSM <- inProcessors.values) incomingFSM doProcess inFlightsBag
    // Sign all fails and fulfills that could have been sent from FSMs above
    for (chan <- all.values) chan process CMD_SIGN
    // Maybe remove successful outgoing FSMs
    opm process inFlightsBag
    next(stateUpdateStream)
  }

  // A payment which waits for a fresh chain tip is looked at again once a new tip comes: a channel may be offline or have nothing to say by then
  // This is done in a thread of channels, as anything which changes a payment
  def onChainTipKnown: Unit = Future(notifyResolvers)(Channel.channelContext)

  // Mainly to prolong FSM timeouts once another add is seen (but not yet committed)
  override def addReceived(add: UpdateAddHtlcExt): Unit = initResolveMemo.getUnchecked(add) match {
    case resolution: ReasonableResolution => inProcessors.get(resolution.fullTag).foreach(_ doProcess resolution)
    case _ => // Do nothing, invalid add will be failed after it gets committed
  }
}
