package finance.valet

import java.net.InetSocketAddress
import java.util.TimerTask
import android.app.Activity
import android.content.{DialogInterface, Intent}
import android.graphics.drawable.Drawable
import android.graphics.{Bitmap, BitmapFactory}
import android.os.Bundle
import android.view.{View, ViewGroup}
import android.widget._
import androidx.appcompat.app.AlertDialog
import androidx.recyclerview.widget.RecyclerView
import androidx.transition.TransitionManager
import androidx.cardview.widget.CardView
import finance.valet.BaseActivity.StringOps
import finance.valet.Colors._
import finance.valet.HubActivity._
import finance.valet.R.string._
import finance.valet.utils.LocalBackup
import com.chauthai.swipereveallayout.{SwipeRevealLayout, ViewBinderHelper}
import com.danilomendes.progressbar.InvertedTextProgressbar
import com.github.mmin18.widget.RealtimeBlurView
import com.google.android.material.button.MaterialButtonToggleGroup.OnButtonCheckedListener
import com.google.android.material.button.{MaterialButton, MaterialButtonToggleGroup}
import com.google.common.cache.LoadingCache
import com.indicator.ChannelIndicatorLine
import com.ornach.nobobutton.NoboButton
import com.softwaremill.quicklens._
import fr.acinq.bitcoin._
import fr.acinq.eclair._
import fr.acinq.eclair.blockchain.EclairWallet
import fr.acinq.eclair.blockchain.BroadcastResult
import fr.acinq.eclair.blockchain.electrum.ElectrumWallet.{GenerateTxResponse, RBFResponse, TransactionNotSeen, TransactionRejected, WalletReady}
import fr.acinq.eclair.blockchain.electrum.{ElectrumData, ElectrumEclairWallet, ElectrumWallet, SentTx}
import fr.acinq.eclair.blockchain.fee.{FeeratePerByte, FeeratePerKw}
import fr.acinq.eclair.channel._
import fr.acinq.eclair.transactions.{LocalFulfill, RemoteFulfill, Scripts}
import fr.acinq.eclair.wire.{FullPaymentTag, NodeAnnouncement, PaymentTagTlv, UnknownNextPeer}
import immortan.ChannelListener.Malfunction
import immortan.ChannelMaster.{OutgoingAdds, RevealedLocalFulfills}
import immortan.PathFinder.{ExpectedFees, GetExpectedRouteFees}
import immortan.Ticker.USD_TICKER
import immortan._
import immortan.crypto.CanBeRepliedTo
import immortan.crypto.Tools._
import immortan.fsm._
import immortan.sqlite.SQLiteData
import immortan.utils.ImplicitJsonFormats._
import immortan.utils._
import org.apmem.tools.layouts.FlowLayout
import org.ndeftools.Message
import org.ndeftools.util.activity.NfcReaderActivity
import rx.lang.scala.{Observable, Subscription}
import scodec.bits.ByteVector
import spray.json._

import java.text.DecimalFormat
import scala.collection.JavaConverters._
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.duration._
import scala.concurrent.{Await, Future}
import scala.util.{Random, Success, Try}


object HubActivity {
  case class ReviewFeeAction(openDraftEdit: Boolean,
                             preserveIntent: Boolean,
                             shouldSign: Boolean,
                             shouldBroadcast: Boolean)

  def reviewFeeActionFor(rejected: OnChainSendRecoveryCoordinator.BroadcastRejected): ReviewFeeAction =
    ReviewFeeAction(
      openDraftEdit = rejected.isMinRelayFee,
      preserveIntent = true,
      shouldSign = false,
      shouldBroadcast = false
    )

  def isCurrentReviewGeneration(callbackGeneration: Long, currentGeneration: Long): Boolean =
    callbackGeneration == currentGeneration

  def isApprovedFinalSend(callbackGeneration: Long,
                          currentGeneration: Long,
                          approvedGenerationAndFingerprint: Option[(Long, String)],
                          tx: Transaction): Boolean =
    isCurrentReviewGeneration(callbackGeneration, currentGeneration) &&
      approvedGenerationAndFingerprint.contains(callbackGeneration -> UnsignedIntentFingerprint.of(tx))

  var txInfos: Iterable[TxInfo] = Nil
  var paymentInfos: Iterable[PaymentInfo] = Nil
  var lnUrlPayLinks: Iterable[LNUrlPayLink] = Nil
  var relayedPreimageInfos: Iterable[RelayedPreimageInfo] = Nil
  // Run clear up method once on app start, do not re-run it every time this activity gets restarted
  lazy val markAsFailedOnce: Unit = LNParams.cm.markAsFailed(paymentInfos, LNParams.cm.allInChannelOutgoing)
  val disaplyThreshold: Long = System.currentTimeMillis

  var lastHostedReveals: Map[ByteVector32, RevealedLocalFulfills] = Map.empty
  var lastInChannelOutgoing: Map[FullPaymentTag, OutgoingAdds] = Map.empty
  var allInfos: Seq[TransactionDetails] = Nil
  var instance: HubActivity = _

  def requestHostedChannel(ticker: Ticker): Unit = {
    val localParams = LNParams.makeChannelParams(isFunder = false, LNParams.minChanDustLimit)
    def implant(cs: Commitments, channel: ChannelHosted): Unit = RemotePeerActivity.implantNewChannel(cs, channel)
    new HCOpenHandler(LNParams.syncParams.sts, randomBytes32, localParams.defaultFinalScriptPubKey, ticker, LNParams.cm) {
      // Stop automatic HC opening attempts on getting any kind of local/remote error, this won't be triggered on disconnect
      def onEstablished(cs: Commitments, channel: ChannelHosted): Unit = implant(cs, channel)
      def onFailure(reason: Throwable): Unit = none
    }
  }

  def dangerousHCRevealed(fullTag: FullPaymentTag): List[LocalFulfill] = ChannelMaster.dangerousHCRevealed(lastHostedReveals, LNParams.blockCount.get, fullTag.paymentHash).toList
  def itemsToTags: Map[Int, String] = Map(R.id.bitcoinPayments -> "bitcoinPayments", R.id.lightningPayments -> "lightningPayments", R.id.relayedPayments -> "relayedPayments", R.id.payMarketLinks -> "payMarketLinks")
  def incoming(amount: MilliSatoshi): String = WalletApp.denom.directedWithSign(incoming = amount, outgoing = 0L.msat, cardOut, cardIn, cardZero, isIncoming = true)
  def hasItems: Boolean = txInfos.nonEmpty || paymentInfos.nonEmpty || lnUrlPayLinks.nonEmpty || relayedPreimageInfos.nonEmpty

  // Who gets paid by a boosted tx, taken from outputs of this very tx: a user confirms what gets signed and not what a tx is said to be
  def boostDestinations(response: GenerateTxResponse): Seq[BaseActivity.AddressPresentation.ConfirmDestination] =
    BaseActivity.AddressPresentation.confirmDestinations(for (txOut <- response.tx.txOut if !response.data.isMine(txOut)) yield {
      val address = publicKeyScriptToAddress(txOut.publicKeyScript, response.data.ewt.chainHash)
      address.getOrElse(txOut.publicKeyScript.toHex) -> txOut.amount.toMilliSatoshi.asSome
    })

  // Payments to given recipients which others are not known to have
  def unseenPaymentsTo(scripts: Set[ByteVector], sentTxs: List[SentTx]): List[SentTx] =
    sentTxs.filter(sent => sent.status != SentTx.SEEN && sent.tx.txOut.exists(scripts contains _.publicKeyScript))

  def shouldHideTxInfo(info: TxInfo): Boolean = shouldHideTxDescription(info.description, WalletApp.hideZeroOutputs)

  // RBF boost/cancel replacements are stored with no addresses (they are built from an existing tx,
  // not from a recipient list), so they must not be mistaken for txs with 0 outputs to Valet.
  def shouldHideTxDescription(description: TxDescription, hideZeroOutputs: Boolean): Boolean =
    hideZeroOutputs && (description match {
      case desc: PlainTxDescription => desc.addresses.isEmpty && desc.rbf.isEmpty
      case _ => false
    })

  def productionSnapshotFor(identity: BroadcastCandidateIdentity,
                            tx: Transaction,
                            totalFeeSat: Long,
                            totalAmountSat: Long,
                            updatedAtMs: Long): BroadcastCandidateSnapshot = {
    BroadcastCandidateSnapshot(
      identity = identity,
      unsignedTxBytesHash = UnsignedIntentFingerprint.of(tx),
      signedTxBytesHash = tx.whash.toHex,
      totalFeeSat = totalFeeSat,
      totalAmountSat = totalAmountSat,
      inputIds = tx.txIn.map(in => s"${in.outPoint.hash}:${in.outPoint.index}").toVector,
      outputRows = tx.txOut.map(out => out.publicKeyScript.toString -> out.amount.toLong).toVector,
      version = tx.version,
      lockTime = tx.lockTime,
      inputSequences = tx.txIn.map(_.sequence).toVector,
      updatedAtMs = updatedAtMs
    )
  }

  def rbfRouteAfterPrecheck[P, T](checked: Future[P],
                                  generation: => Future[T],
                                  onPrecheckError: Throwable => Unit,
                                  onGenerationError: Throwable => Unit): Future[T] = checked
    .map(_ => Right(()): Either[Throwable, Unit])
    .recover { case err => Left(err) }
    .flatMap {
      case Left(err) =>
        onPrecheckError(err)
        Future.failed(err)
      case Right(_) =>
        generation.recoverWith { case err =>
          onGenerationError(err)
          Future.failed(err)
        }
    }

  // A tx which replaces another one, it is shown to a user together with a feerate which it was made for
  // This very tx is sent if a user agrees: another one could have a higher fee, which may be taken from what a recipient gets
  case class ReviewedReplacement(rate: FeeratePerKw, response: GenerateTxResponse) {
    // While a user was looking at it, its coins could have been spent by another tx of ours, and a tx which does not signal RBF could have got to a network
    def canStillReplace(replacedTx: Transaction, data: ElectrumData): Boolean = {
      val isReplaceable = replacedTx.txIn.forall(_.sequence <= EclairWallet.OPT_IN_FULL_RBF) || data.isNotSeen(replacedTx.txid)
      val spendable = data.utxos.map(_.item.outPoint).toSet ++ replacedTx.txIn.map(_.outPoint)
      isReplaceable && response.tx.txIn.forall(spendable contains _.outPoint)
    }
  }

  private def shortTxid(txid: ByteVector32): String = txid.toHex.take(12)

  private def feeRateSatPerVbyte(rate: FeeratePerKw): String = {
    val satPerVbyte = BigDecimal(rate.toLong) / BigDecimal(250)
    satPerVbyte.bigDecimal.stripTrailingZeros.toPlainString
  }

  private def generationCodeLabel(code: Int): String = code match {
    case ElectrumWallet.GENERATION_FAIL => "generation-fail"
    case ElectrumWallet.PARENTS_MISSING => "parents-missing"
    case ElectrumWallet.FOREIGN_INPUTS => "foreign-inputs"
    case ElectrumWallet.RBF_DISABLED => "rbf-disabled"
    case ElectrumWallet.FORGED_TX => "forged-tx"
    case other => s"unknown-$other"
  }

  def rbfGenerationDiagnostic(flow: String,
                              previousTxid: ByteVector32,
                              requestedRate: FeeratePerKw,
                              result: Either[Int, GenerateTxResponse]): String = result match {
    case Right(generated) =>
      val candidateTxid = generated.tx.txid
      s"flow=$flow stage=generated requested_sat_vb=${feeRateSatPerVbyte(requestedRate)} prev=${shortTxid(previousTxid)} candidate=${shortTxid(candidateTxid)} same_txid=${candidateTxid == previousTxid}"
    case Left(code) =>
      s"flow=$flow stage=generation-left requested_sat_vb=${feeRateSatPerVbyte(requestedRate)} prev=${shortTxid(previousTxid)} code=${generationCodeLabel(code)}"
  }

  def rbfStageExceptionDiagnostic(flow: String,
                                  stage: String,
                                  previousTxid: ByteVector32,
                                  requestedRate: FeeratePerKw,
                                  error: Throwable): String =
    s"flow=$flow stage=${stage}-exception requested_sat_vb=${feeRateSatPerVbyte(requestedRate)} prev=${shortTxid(previousTxid)} error_class=${error.getClass.getSimpleName}"

  def rbfGenerationExceptionDiagnostic(flow: String,
                                       previousTxid: ByteVector32,
                                       requestedRate: FeeratePerKw,
                                       error: Throwable): String =
    rbfStageExceptionDiagnostic(flow = flow, stage = "generation", previousTxid = previousTxid, requestedRate = requestedRate, error = error)

  def rbfBroadcastDiagnostic(flow: String,
                             previousTxid: ByteVector32,
                             candidateTxid: ByteVector32,
                             requestedRate: FeeratePerKw,
                             result: BroadcastResult): String = {
    val base = s"flow=$flow stage=broadcast requested_sat_vb=${feeRateSatPerVbyte(requestedRate)} prev=${shortTxid(previousTxid)} candidate=${shortTxid(candidateTxid)} same_txid=${candidateTxid == previousTxid}"
    result match {
      case BroadcastResult.Sent =>
        s"$base outcome=accepted"
      case rejected: BroadcastResult.ExplicitRejected =>
        val rejectionType = rejected.rejectionType.getOrElse("unknown")
        val required = rejected.requiredTotalFeeSat.map(_.toString).getOrElse("none")
        s"$base outcome=rejected rejection_type=$rejectionType required_total_fee_sat=$required"
      case BroadcastResult.NotSent =>
        s"$base outcome=not-sent"
      case unknown: BroadcastResult.UnknownOutcome =>
        s"$base outcome=unknown kind=${unknown.kind} detail_present=${unknown.detail.exists(_.nonEmpty)}"
    }
  }
}

class HubActivity extends NfcReaderActivity with ChanErrorHandlerActivity with ExternalDataChecker with ChoiceReceiver with ChannelListener with CanBeRepliedTo { me =>
  private[this] final val BACKUP_DIRECTORY_REQUEST_CODE = 114
  private[this] lazy val expiresInBlocks = getResources.getStringArray(R.array.expires_in_blocks)
  private[this] lazy val partsInFlight = getResources.getStringArray(R.array.parts_in_flight)
  private[this] lazy val pctCollected = getResources.getStringArray(R.array.pct_collected)
  private[this] lazy val inBlocks = getResources.getStringArray(R.array.in_blocks)
  private[this] lazy val lnSplitNotice = getString(tx_ln_notice_split)
  private[this] lazy val lnDefTitle = getString(tx_ln)

  private[this] lazy val paymentTypeIconIds =
    List(R.id.btcIncoming, R.id.btcInBoosted, R.id.btcOutBoosted, R.id.btcOutCancelled, R.id.btcOutgoing,
      R.id.lnIncoming, R.id.lnOutgoing, R.id.lnRouted, R.id.btcLn, R.id.lnBtc, R.id.lnOutgoing)

  private[this] lazy val bottomBlurringArea = findViewById(R.id.bottomBlurringArea).asInstanceOf[RealtimeBlurView]
  private[this] lazy val bottomActionBar = findViewById(R.id.bottomActionBar).asInstanceOf[LinearLayout]
  private[this] lazy val contentWindow = findViewById(R.id.contentWindow).asInstanceOf[RelativeLayout]
  private[this] lazy val itemsList = findViewById(R.id.itemsList).asInstanceOf[ListView]

  lazy val walletCards = new WalletCardsViewHolder
  private[this] val viewBinderHelper = new ViewBinderHelper
  private[this] val CHOICE_RECEIVE_TAG: String = "choiceReceiveTag"
  private[this] final val PENDING_UNKNOWN_BROADCAST_BACKEND = PendingUnknownBroadcastCodec.BackendKey
  private[this] final val PENDING_UNKNOWN_BROADCAST_NETWORK = PendingUnknownBroadcastCodec.NetworkKey
  private[this] final val PENDING_UNKNOWN_BROADCAST_CANDIDATE = PendingUnknownBroadcastCodec.CandidateKey
  private[this] final val PENDING_UNKNOWN_BROADCAST_TXID = PendingUnknownBroadcastCodec.TxidKey
  private[this] final val PENDING_UNKNOWN_BROADCAST_DETAIL = PendingUnknownBroadcastCodec.DetailKey
  private[this] final val PENDING_UNKNOWN_BROADCAST_AT = PendingUnknownBroadcastCodec.RecordedAtKey
  private[this] final val PENDING_UNKNOWN_BROADCAST_STATE = PendingUnknownBroadcastCodec.StateKey
  private[this] final val PENDING_UNKNOWN_BROADCAST_ENTRIES = PendingUnknownBroadcastCodec.EntriesKey

  private[this] object PendingUnknownPrefsStore extends PendingUnknownStore {
    override val coordinationKey: String = "hub-pending-unknown-prefs-store"

    private def fromLegacySingleEntry: Vector[PendingUnknownBroadcast] = {
      val prefs = WalletApp.app.prefs
      PendingUnknownBroadcastCodec.decodeLegacy(
        backend = Option(prefs.getString(PENDING_UNKNOWN_BROADCAST_BACKEND, null)),
        network = Option(prefs.getString(PENDING_UNKNOWN_BROADCAST_NETWORK, null)),
        candidate = Option(prefs.getString(PENDING_UNKNOWN_BROADCAST_CANDIDATE, null)),
        txid = Option(prefs.getString(PENDING_UNKNOWN_BROADCAST_TXID, null)),
        detail = Option(prefs.getString(PENDING_UNKNOWN_BROADCAST_DETAIL, null)),
        recordedAtMs = prefs.getLong(PENDING_UNKNOWN_BROADCAST_AT, 0L),
        stateRaw = Option(prefs.getString(PENDING_UNKNOWN_BROADCAST_STATE, null))
      )
    }

    override def loadAll: Either[String, Vector[PendingUnknownBroadcast]] = {
      val prefs = WalletApp.app.prefs
      Option(prefs.getString(PENDING_UNKNOWN_BROADCAST_ENTRIES, null)) match {
        case None => Right(fromLegacySingleEntry)
        case Some(raw) =>
          PendingUnknownBroadcastCodec.decodeResult(raw) match {
            case PendingUnknownBroadcastCodec.Decoded(entries) => Right(entries)
            case PendingUnknownBroadcastCodec.Malformed(reason) => Left(s"malformed pending unknown state: $reason")
          }
      }
    }

    override def saveAll(entries: Vector[PendingUnknownBroadcast]): Boolean = {
      val payload = PendingUnknownBroadcastCodec.encode(entries)
      WalletApp.app.prefs.edit
        .putString(PENDING_UNKNOWN_BROADCAST_ENTRIES, payload)
        .remove(PENDING_UNKNOWN_BROADCAST_BACKEND)
        .remove(PENDING_UNKNOWN_BROADCAST_NETWORK)
        .remove(PENDING_UNKNOWN_BROADCAST_CANDIDATE)
        .remove(PENDING_UNKNOWN_BROADCAST_TXID)
        .remove(PENDING_UNKNOWN_BROADCAST_DETAIL)
        .remove(PENDING_UNKNOWN_BROADCAST_AT)
        .remove(PENDING_UNKNOWN_BROADCAST_STATE)
        .commit
    }
  }

  private[this] val recoveryCoordinator = new OnChainSendRecoveryCoordinator(PendingUnknownPrefsStore)
  var openListItems = Set.empty[String]

  private def updateLnCaches: Unit = {
    // Calling these functions on each payment card would be too much computation, hence they are cached
    lastHostedReveals = LNParams.cm.allHostedCommits.flatMap(_.revealedFulfills).groupBy(_.theirAdd.paymentHash)
    lastInChannelOutgoing = LNParams.cm.allInChannelOutgoing
  }

  // PAYMENT LIST

  def reloadTxInfos: Unit = txInfos = WalletApp.txDataBag.listRecentTxs(20).iterable(WalletApp.txDataBag.toTxInfo)
  def reloadPaymentInfos: Unit = paymentInfos = LNParams.cm.payBag.listRecentPayments(20).iterable(LNParams.cm.payBag.toPaymentInfo)
  def reloadRelayedPreimageInfos: Unit = relayedPreimageInfos = LNParams.cm.payBag.listRecentRelays(20).iterable(LNParams.cm.payBag.toRelayedPreimageInfo)
  def reloadPayMarketInfos: Unit = lnUrlPayLinks = WalletApp.lnUrlPayBag.listRecentLinks(20).iterable(WalletApp.lnUrlPayBag.toLinkInfo)

  def refreshPendingTxStatuses: Unit = {
    val pendingTxs = WalletApp.txDataBag.listPendingTxs(LNParams.minDepthBlocks).iterable(WalletApp.txDataBag.toTxInfo)
    for {
      txInfo <- pendingTxs
      relatedChainWallet <- LNParams.chainWallets.findByPubKey(pub = txInfo.pubKey)
      res <- relatedChainWallet.doubleSpent(txInfo.tx)
      if res.depth != txInfo.depth || res.isDoubleSpent != txInfo.isDoubleSpent
    } WalletApp.txDataBag.updStatus(txInfo.txid, res.depth, updatedStamp = res.stamp, res.isDoubleSpent)
  }

  def isImportantItem: PartialFunction[TransactionDetails, Boolean] = {
    case anyFreshInfo if anyFreshInfo.updatedAt > disaplyThreshold => true
    case info: PaymentInfo => info.status == PaymentStatus.PENDING
    case info: TxInfo => !info.isConfirmed && !info.isDoubleSpent
    case _ => false
  }

  def updAllInfos: Unit = UITask {
    val filteredTxs = txInfos.filterNot(shouldHideTxInfo)
    val exceptRouted = List(filteredTxs, paymentInfos, lnUrlPayLinks)
    val dr = LNParams.cm.delayedRefunds.asSome.filter(_.totalAmount > 0L.msat)
    val itemsToDisplayMap = Map(R.id.bitcoinPayments -> filteredTxs, R.id.lightningPayments -> paymentInfos, R.id.relayedPayments -> relayedPreimageInfos, R.id.payMarketLinks -> lnUrlPayLinks)
    val allVisibleInfos = if (isSearchOn) exceptRouted else walletCards.toggleGroup.getCheckedButtonIds.asScala.map(_.toInt).map(itemsToDisplayMap)
    allInfos = SemanticOrder.makeSemanticOrder(allVisibleInfos.flatten ++ exceptRouted.flatMap(_ filter isImportantItem) ++ dr)
  }.run

  def loadRecent: Unit = {
    WalletApp.txDataBag.db.txWrap {
      reloadRelayedPreimageInfos
      reloadPayMarketInfos
      reloadPaymentInfos
      reloadTxInfos
      updAllInfos
    }
  }

  def loadSearch(query: String): Unit = WalletApp.txDataBag.db.txWrap {
    txInfos = WalletApp.txDataBag.searchTransactions(query).iterable(WalletApp.txDataBag.toTxInfo)
    paymentInfos = LNParams.cm.payBag.searchPayments(query).iterable(LNParams.cm.payBag.toPaymentInfo)
    lnUrlPayLinks = WalletApp.lnUrlPayBag.searchLinks(query).iterable(WalletApp.lnUrlPayBag.toLinkInfo)
    updAllInfos
  }

  val searchWorker: ThrottledWork[String, Unit] = new ThrottledWork[String, Unit] {
    def work(query: String): Observable[Unit] = Rx.ioQueue.map(_ => if (query.nonEmpty) loadSearch(query) else loadRecent)
    def process(userTypedQuery: String, searchLoadResultEffect: Unit): Unit = paymentAdapterDataChanged.run
  }

  val payLinkImageMemo: LoadingCache[Bytes, Bitmap] = memoize {
    bytes => BitmapFactory.decodeByteArray(bytes, 0, bytes.length)
  }

  val paymentsAdapter: BaseAdapter = new BaseAdapter {
    override def getItem(pos: Int): TransactionDetails = allInfos(pos)
    override def getItemId(position: Int): Long = position
    override def getCount: Int = allInfos.size

    override def getView(position: Int, savedView: View, parent: ViewGroup): View = getItem(position) match { case item =>
      val view = if (null == savedView) getLayoutInflater.inflate(R.layout.frag_payment_line, null) else savedView.asInstanceOf[View]
      val holder = if (null == view.getTag) new PaymentLineViewHolder(view) else view.getTag.asInstanceOf[PaymentLineViewHolder]
      if (openListItems contains item.identity) holder.expand(item) else holder.collapse(item)
      setVisMany(item.isExpandedItem -> holder.spacer, !item.isExpandedItem -> holder.spacer1)
      viewBinderHelper.bind(holder.swipeWrap, item.identity)
      holder.currentDetails = item
      holder.updateDetails
      view
    }
  }

  def retryPayment(feeReserve: MilliSatoshi, info: PaymentInfo): Unit = LNParams.cm.checkIfSendable(info.paymentHash) match {
    // A payment which is shown as failed may be a paid one: its preimage is stored first, and an app may be stopped before a payment is marked as sent
    case Some(PaymentInfo.NOT_SENDABLE_SUCCESS) => snack(contentWindow, getString(error_ln_send_done_already).html, dialog_ok, _.dismiss)
    case Some(_) => snack(contentWindow, getString(error_ln_send_in_flight).html, dialog_ok, _.dismiss)

    case None => new HasTypicalChainFee {
      private val cmd = LNParams.cm.makeSendCmd(info.prExt, LNParams.cm.all.values.toList, feeReserve, info.sent).modify(_.split.totalSum).setTo(info.sent)
      replaceOutgoingPayment(ext = info.prExt, description = info.description, action = info.action, sentAmount = cmd.split.myPart, seenAt = info.seenAt)
      LNParams.cm.localSend(cmd)
    }
  }

  class PaymentLineViewHolder(itemView: View) extends RecyclerView.ViewHolder(itemView) { self =>
    val extraInfo: FlowLayout = itemView.findViewById(R.id.extraInfo).asInstanceOf[FlowLayout]
    val swipeWrap: SwipeRevealLayout = itemView.asInstanceOf[SwipeRevealLayout]

    val spacer: View = swipeWrap.findViewById(R.id.spacer)
    val spacer1: View = swipeWrap.findViewById(R.id.spacer1)
    spacer1.setZ(Float.MaxValue)

    val paymentCardContainer: View = swipeWrap.findViewById(R.id.paymentCardContainer)
    val setItemLabel: NoboButton = swipeWrap.findViewById(R.id.setItemLabel).asInstanceOf[NoboButton]
    val removeItem: NoboButton = swipeWrap.findViewById(R.id.removeItem).asInstanceOf[NoboButton]
    val shareItem: NoboButton = swipeWrap.findViewById(R.id.shareItem).asInstanceOf[NoboButton]

    val nonLinkContainer: LinearLayout = swipeWrap.findViewById(R.id.nonLinkContainer).asInstanceOf[LinearLayout]
    val detailsAndStatus: RelativeLayout = swipeWrap.findViewById(R.id.detailsAndStatus).asInstanceOf[RelativeLayout]
    val description: TextView = swipeWrap.findViewById(R.id.description).asInstanceOf[TextView]
    val statusIcon: ImageView = swipeWrap.findViewById(R.id.statusIcon).asInstanceOf[ImageView]
    val labelIcon: ImageView = swipeWrap.findViewById(R.id.labelIcon).asInstanceOf[ImageView]
    val amount: TextView = swipeWrap.findViewById(R.id.amount).asInstanceOf[TextView]
    val meta: TextView = swipeWrap.findViewById(R.id.meta).asInstanceOf[TextView]

    val linkContainer: RelativeLayout = swipeWrap.findViewById(R.id.linkContainer).asInstanceOf[RelativeLayout]
    val marketLabel: TextView = swipeWrap.findViewById(R.id.marketLabel).asInstanceOf[TextView]
    val marketInfo: TextView = swipeWrap.findViewById(R.id.marketInfo).asInstanceOf[TextView]
    val linkImage: ImageView = swipeWrap.findViewById(R.id.linkImage).asInstanceOf[ImageView]
    val linkImageWrap: View = swipeWrap.findViewById(R.id.linkImageWrap)
    itemView.setTag(this)

    val paymentTypeIconViews: List[View] = paymentTypeIconIds.map(swipeWrap.findViewById)
    val iconMap: Map[Int, View] = paymentTypeIconIds.zip(paymentTypeIconViews).toMap
    var currentDetails: TransactionDetails = _
    var lastVisibleIconId: Int = -1

    paymentCardContainer setOnClickListener onButtonTap(ractOnTap)
    setItemLabel setOnClickListener onButtonTap(doSetItemLabel)
    removeItem setOnClickListener onButtonTap(doRemoveItem)
    shareItem setOnClickListener onButtonTap(doShareItem)

    // MENU BUTTONS

    def doViewInvoice(info: PaymentInfo): Unit = goToWithValue(ClassNames.qrInvoiceActivityClass, info.prExt)
    def doCallPayLink(info: LNUrlPayLink): Unit = runAnd(InputParser.value = info.payLink.get)(me checkExternalData noneRunnable)

    def doSetItemLabel: Unit = {
      val (container, extraInputLayout, extraInput) = singleInputPopup
      val builder = titleBodyAsViewBuilder(title = null, body = container)
      mkCheckForm(proceed, none, builder, dialog_ok, dialog_cancel)
      extraInputLayout.setHint(dialog_set_label)
      showKeys(extraInput)

      def proceed(alert: AlertDialog): Unit = runAnd(alert.dismiss) {
        val optionalInput = Option(extraInput.getText.toString).map(trimmed).filter(_.nonEmpty)

        currentDetails match {
          case info: LNUrlPayLink => WalletApp.lnUrlPayBag.updDescription(info.description.copy(label = optionalInput), info.domain, info.payString)
          case info: PaymentInfo => LNParams.cm.payBag.updDescription(info.description.copy(label = optionalInput), info.paymentHash)
          case info: TxInfo => WalletApp.txDataBag.updDescription(info.description.withNewLabel(optionalInput), info.txid)
          case _ =>
        }
      }
    }

    def doRemoveItem: Unit = {
      def proceed: Unit = currentDetails match {
        case info: LNUrlPayLink => WalletApp.lnUrlPayBag.remove(info.payString)
        case info: PaymentInfo => LNParams.cm.payBag.removePaymentInfo(info.paymentHash)
        case _ => // Other items are not removable currently
      }

      val builder = new AlertDialog.Builder(me).setMessage(confirm_remove_item)
      mkCheckForm(alert => runAnd(alert.dismiss)(proceed), none, builder, dialog_ok, dialog_cancel)
    }

    def doShareItem: Unit = currentDetails match {
      case info: TxInfo => me share getString(share_chain_tx).format(info.txString)
      case info: LNUrlPayLink => me share info.payString
      case info: PaymentInfo =>
        val externalInfo = info.description.externalInfo.getOrElse("n/a")
        val report = LNParams.cm.dataBag.tryGetReport(info.paymentHash).getOrElse("n/a")
        val preimage = Some(info.preimage.toHex).filter(realPreimage => ChannelMaster.NO_PREIMAGE.toHex != realPreimage).getOrElse("n/a")
        me share getString(share_ln_payment).format(info.prExt.raw, info.paymentHash.toHex, externalInfo, info.prExt.pr.nodeId.toString, preimage, report)
      case _ =>
    }

    def ractOnTap: Unit = currentDetails match {
      case info: DelayedRefunds => showPending(info)
      case info: LNUrlPayLink => doCallPayLink(info)
      case info: TransactionDetails =>
        val isVisible = extraInfo.getVisibility == View.VISIBLE
        if (isVisible) collapse(info) else expand(info)
    }

    // DANGEROUS HC STUFF

    def getStallingCommits(localFulfills: List[LocalFulfill], info: PaymentInfo): String = {
      val hcStates = LNParams.cm.allHostedCommits.map(commits => commits.channelId -> commits).toMap
      val affectedHcStates = localFulfills.map(_.theirAdd.channelId).toSet.flatMap(hcStates.get)
      val details = for (hc <- affectedHcStates) yield ChanActivity.getDetails(hc, "n/a")
      details.mkString("\n\n====\n\n")
    }

    def warnDangerousHc(info: PaymentInfo): Unit = {
      val myFulfills = dangerousHCRevealed(info.fullTag)
      val title = getString(error_hc_dangerous_state).asColoredView(R.color.buttonRed)
      val paymentAmount = WalletApp.denom.parsedWithSign(myFulfills.map(_.theirAdd.amountMsat).sum, cardOut, cardZero)
      val closestExpiry = WalletApp.app.plurOrZero(myFulfills.map(_.theirAdd.cltvExpiry.underlying).min - LNParams.blockCount.get, inBlocks)

      def stampProof(tx: Transaction)(alert: AlertDialog): Unit = {
        val txOrder = SemanticOrder(id = info.identity, order = Long.MinValue).asSome
        val infoOrder = SemanticOrder(id = info.identity, order = -System.currentTimeMillis).asSome
        val infoDesc1 = info.description.modify(_.proofTxid).setTo(tx.txid.toHex.asSome).modify(_.semanticOrder).setTo(infoOrder)
        WalletApp.txDescriptions(tx.txid) = OpReturnTxDescription(myFulfills.map(_.ourPreimage), label = None, semanticOrder = txOrder)
        alert.dismiss

        runFutureProcessOnUI(notifyAndBroadcast(LNParams.chainWallets.lnWallet, tx), onFail) {
          case true => LNParams.cm.payBag.updDescription(infoDesc1, info.paymentHash)
          case false => onFail(error = me getString error_btc_broadcast_fail)
        }
      }

      def shareDetails(alert: AlertDialog): Unit = {
        me share getStallingCommits(myFulfills, info)
        alert.dismiss
      }

      def onCan(response: GenerateTxResponse): Unit = {
        val formattedFee = WalletApp.denom.directedWithSign(0L.msat, response.fee.toMilliSatoshi, cardOut, cardIn, cardZero, isIncoming = false)
        val msg = getString(error_hc_revealed_preimage).format(getString(error_hc_option_can_stamp).format(paymentAmount, formattedFee), paymentAmount, closestExpiry).html
        mkCheckFormNeutral(stampProof(response.tx), none, shareDetails, new AlertDialog.Builder(me).setCustomTitle(title).setMessage(msg), dialog_stamp, dialog_cancel, dialog_share)
      }

      def onCanNot(error: Throwable): Unit = {
        val msg = getString(error_hc_revealed_preimage).format(getString(error_hc_option_can_not_stamp), paymentAmount, closestExpiry).html
        mkCheckFormNeutral(_.dismiss, none, shareDetails, new AlertDialog.Builder(me).setCustomTitle(title).setMessage(msg), dialog_ok, noRes = -1, dialog_share)
      }

      val chainAddress = Await.result(LNParams.chainWallets.lnWallet.getReceiveAddresses, atMost = 40.seconds).firstAccountAddress
      val rate = LNParams.feeRates.info.onChainFeeConf.feeEstimator.getFeeratePerKw(LNParams.feeRates.info.onChainFeeConf.feeTargets.fundingBlockTarget)
      runFutureProcessOnUI(LNParams.chainWallets.lnWallet.sendPreimageBroadcast(myFulfills.map(_.ourPreimage).toSet, LNParams.addressToPubKeyScript(chainAddress), rate), onCanNot)(onCan)
    }

    // PENDING CHANNEL REFUNDS

    def showPending(info: DelayedRefunds): Unit = {
      val adapter = new ArrayAdapter(me, R.layout.frag_delayed_refunds, R.id.text1, info.txToParent.toArray) {
        override def getView(position: Int, convertView: View, parentViewGroup: ViewGroup): View = {
          val view: View = super.getView(position, convertView, parentViewGroup)
          val text1 = view.findViewById(R.id.text1).asInstanceOf[TextView]
          val text2 = view.findViewById(R.id.text2).asInstanceOf[TextView]

          getItem(position) match {
            case tx ~ _ if LNParams.blockCount.get == 0L =>
              text1.setText(incoming(tx.txOut.head.amount.toMilliSatoshi).html)
              text2.setText(inBlocks.head)

            case tx ~ Some(at) =>
              val blocksDone = LNParams.blockCount.get - at.blockHeight
              val csv = math.max(Scripts.csvTimeouts(tx).values.headOption.getOrElse(0L) - blocksDone, 0L)
              val cltv = math.max(Scripts.cltvTimeout(tx) - LNParams.blockCount.get, 0L)
              text2.setText(WalletApp.app.plurOrZero(cltv + csv, inBlocks).html)
              text1.setText(incoming(tx.txOut.head.amount.toMilliSatoshi).html)

            case tx ~ None =>
              val csvEstimate = math.max(Scripts.csvTimeouts(tx).values.headOption.getOrElse(0L), 0L)
              val cltv = math.max(Scripts.cltvTimeout(tx) - LNParams.blockCount.get, 0L)
              text1.setText(incoming(tx.txOut.head.amount.toMilliSatoshi).html)
              text2.setText(inBlocks.last.format(cltv + csvEstimate).html)
          }

          view
        }
      }

      val list = selectorList(adapter)
      val title = getString(delayed_refunding_ext).asDefView
      titleBodyAsViewBuilder(title, list).show
      list.setDividerHeight(0)
      list.setDivider(null)
    }

    // CPFP / RBF

    def boostCPFP(info: TxInfo): Unit = LNParams.chainWallets.findByPubKey(info.pubKey) match {
      case None => snack(contentWindow, getString(error_btc_no_wallet).html, dialog_ok, _.dismiss)
      case Some(fromWallet) => doBoostCPFP(fromWallet, info)
    }

    def doBoostCPFP(fromWallet: ElectrumEclairWallet, info: TxInfo): Unit = {
      val fromOutPoints = for (txOutputIndex <- info.tx.txOut.indices) yield OutPoint(info.tx.hash, txOutputIndex)
      val chainAddress = Await.result(LNParams.chainWallets.lnWallet.getReceiveAddresses, atMost = 40.seconds).firstAccountAddress
      val chainPubKeyScript = LNParams.addressToPubKeyScript(chainAddress)
      val receivedMsat = info.receivedSat.toMilliSatoshi

      val body = getLayoutInflater.inflate(R.layout.frag_input_cpfp, null).asInstanceOf[ScrollView]
      val cpfpCurrent = new TwoSidedItem(body.findViewById(R.id.cpfpCurrent), getString(tx_cpfp_current), new String)
      val cpfpAfter = new TwoSidedItem(body.findViewById(R.id.cpfpAfter), getString(tx_cpfp_after), new String)

      val blockTarget = LNParams.feeRates.info.onChainFeeConf.feeTargets.fundingBlockTarget
      val target = LNParams.feeRates.info.onChainFeeConf.feeEstimator.getFeeratePerKw(blockTarget)
      lazy val feeView = new FeeView[GenerateTxResponse](FeeratePerByte(target), body) {
        rate = target

        worker = new ThrottledWork[String, GenerateTxResponse] {
          def work(reason: String): Observable[GenerateTxResponse] = Rx fromFutureOnIo fromWallet.makeCPFP(fromOutPoints.toSet, chainPubKeyScript, rate)
          def process(reason: String, response: GenerateTxResponse): Unit = update(feeOpt = response.fee.toMilliSatoshi.asSome, showIssue = false)
          override def error(exc: Throwable): Unit = update(feeOpt = None, showIssue = true)
        }

        override def update(feeOpt: Option[MilliSatoshi], showIssue: Boolean): Unit = UITask {
          val currentAmount = WalletApp.denom.directedWithSign(incoming = receivedMsat, outgoing = 0L.msat, cardOut, cardIn, cardZero, isIncoming = true)
          val afterAmount = WalletApp.denom.directedWithSign(feeOpt.map(receivedMsat.-).getOrElse(receivedMsat), 0L.msat, cardOut, cardIn, cardZero, isIncoming = true)
          updatePopupButton(getPositiveButton(alert), feeOpt.isDefined)
          cpfpCurrent.secondItem.setText(currentAmount.html)
          cpfpAfter.secondItem.setText(afterAmount.html)
          super.update(feeOpt, showIssue)
        }.run
      }

      def attempt(alert: AlertDialog): Unit = {
        val cpfpBumpOrder = SemanticOrder(info.txid.toHex, System.currentTimeMillis)
        // Only update parent semantic order if it does not already have one, record it BEFORE sending CPFP
        val parentDescWithOrder = info.description.withNewOrderCond(cpfpBumpOrder.copy(order = Long.MinValue).asSome)
        WalletApp.txDataBag.updDescription(parentDescWithOrder, info.txid)
        alert.dismiss

        for {
          check <- fromWallet.doubleSpent(info.tx) if check.depth < 1 && !check.isDoubleSpent
          cpfpResponse <- fromWallet.makeCPFP(fromOutPoints.toSet, chainPubKeyScript, feeView.rate)
          bumpDescription = PlainTxDescription(chainAddress :: Nil, None, cpfpBumpOrder.asSome, None, cpfpOf = info.txid.asSome)
          // Record this description before sending, otherwise we won't be able to know a memo, label and semantic order
          _ = WalletApp.txDescriptions(cpfpResponse.tx.txid) = bumpDescription
          isSent <- notifyAndBroadcast(fromWallet, cpfpResponse.tx)
        } if (isSent) {
          // Parent semantic order is already updated, now we also update CPFP parent info
          WalletApp.txDataBag.updDescription(parentDescWithOrder.withNewCPFPBy(cpfpResponse.tx.txid), info.txid)
        } else {
          // We revert the whole description back since CPFP has failed
          WalletApp.txDataBag.updDescription(info.description, info.txid)
          onFail(me getString error_btc_broadcast_fail)
        }
      }

      lazy val alert = {
        val builder = titleBodyAsViewBuilder(getString(tx_cpfp_explain).asDefView, body)
        mkCheckForm(attempt, none, builder, dialog_ok, dialog_cancel)
      }

      feeView.update(feeOpt = None, showIssue = false)
      feeView.customFeerateOption.performClick
    }

    // This is what a user has agreed to, so it is either sent as is or not sent at all
    def sendReplacement(fromWallet: ElectrumEclairWallet, info: TxInfo, replacement: ReviewedReplacement, mode: Long, flow: String): Unit = {
      val ReviewedReplacement(rate, response) = replacement
      val rbfBumpOrder = SemanticOrder(info.txid.toHex, -System.currentTimeMillis)
      val description = PlainTxDescription(addresses = Nil, None, rbfBumpOrder.asSome, None, None, RBFParams(info.txid, mode).asSome)

      def log(line: String): Unit = LNParams.logBag.put("rbf-diagnostic", line)
      def logFailure(stage: String)(err: Throwable): Unit = log(HubActivity.rbfStageExceptionDiagnostic(flow, stage, info.txid, rate, err))

      val checked = for {
        check <- fromWallet.doubleSpent(info.tx)
        _ = if (check.depth > 0 || check.isDoubleSpent) throw new IllegalStateException("rbf-precheck-not-replaceable")
        current <- fromWallet.getData
        _ = if (!replacement.canStillReplace(info.tx, current.data)) throw new IllegalStateException("rbf-precheck-review-outdated")
      } yield current.data

      def broadcast(data: ElectrumData): Future[BroadcastResult] = {
        log(HubActivity.rbfGenerationDiagnostic(flow, info.txid, rate, response.asRight))
        WalletApp.txDescriptions(response.tx.txid) = description
        // A funding tx of a channel may be what is replaced here, or it may depend on that
        LNParams.cm.cancelFunding(response.tx, data withDescendants Set(info.txid))(notifyAndBroadcastDetailed(fromWallet, response.tx))
      }

      val attempt = HubActivity.rbfRouteAfterPrecheck(checked, checked.flatMap(broadcast), logFailure("precheck"), logFailure("broadcast"))

      attempt.onComplete {
        case Success(outcome) =>
          log(HubActivity.rbfBroadcastDiagnostic(flow, info.txid, response.tx.txid, rate, outcome))
          if (!outcome.isAccepted) onFail(me getString error_btc_broadcast_fail) else {
            val parentLowestOrder = rbfBumpOrder.copy(order = Long.MaxValue)
            val parentDesc = info.description.withNewOrderCond(parentLowestOrder.asSome)
            WalletApp.txDataBag.updDescription(parentDesc, info.txid)
          }

        // A reason is in a log, a user must know that nothing is sent
        case _ => onFail(me getString error_btc_broadcast_fail)
      }
    }

    def boostRBF(info: TxInfo): Unit = LNParams.chainWallets.findByPubKey(info.pubKey) match {
      case None => snack(contentWindow, getString(error_btc_no_wallet).html, dialog_ok, _.dismiss)
      case Some(fromWallet) => doBoostRBF(fromWallet, info)
    }

    def sendAgain(info: TxInfo): Unit = for (fromWallet <- LNParams.chainWallets findByPubKey info.pubKey) {
      runFutureProcessOnUI(notifyAndBroadcastDetailed(fromWallet, info.tx), onFail) { result =>
        // A result of a new check is told later
        if (!result.isAccepted) onFail(me getString error_btc_broadcast_fail)
      }
    }

    def doBoostRBF(fromWallet: ElectrumEclairWallet, info: TxInfo): Unit = {
      val currentFee = WalletApp.denom.parsedWithSign(info.feeSat.toMilliSatoshi, cardOut, cardIn)
      val body = getLayoutInflater.inflate(R.layout.frag_input_rbf, null).asInstanceOf[ScrollView]
      val rbfCurrent = new TwoSidedItem(body.findViewById(R.id.rbfCurrent), getString(tx_rbf_current), new String)
      val rbfDestinationCaption = body.findViewById(R.id.rbfDestinationCaption).asInstanceOf[TextView]
      val rbfDestinationRows = body.findViewById(R.id.rbfDestinationRows).asInstanceOf[LinearLayout]
      val rbfIssue = body.findViewById(R.id.rbfIssue).asInstanceOf[TextView]

      val blockTarget = LNParams.feeRates.info.onChainFeeConf.feeTargets.fundingBlockTarget
      val target = LNParams.feeRates.info.onChainFeeConf.feeEstimator.getFeeratePerKw(blockTarget)
      // It is only used in UI thread
      var reviewed = Option.empty[ReviewedReplacement]

      lazy val feeView: FeeView[(FeeratePerKw, RBFResponse)] = new FeeView[(FeeratePerKw, RBFResponse)](FeeratePerByte(target), body) {
        rate = target

        worker = new ThrottledWork[String, (FeeratePerKw, RBFResponse)] {
          def process(reason: String, response: (FeeratePerKw, RBFResponse)): Unit = response._2.result match {
            case Left(ElectrumWallet.PARENTS_MISSING) => showRbfErrorDesc(tx_rbf_err_parents_missing)
            case Left(ElectrumWallet.FOREIGN_INPUTS) => showRbfErrorDesc(tx_rbf_err_foreign_inputs)
            case Left(ElectrumWallet.RBF_DISABLED) => showRbfErrorDesc(tx_rbf_err_rbf_disabled)
            case Left(ElectrumWallet.FORGED_TX) => showRbfErrorDesc(tx_rbf_err_forged)
            case Right(res) => UITask {
              // If a feerate has changed since then this tx is not what a user wants anymore
              if (response._1 != rate) worker addWork "RATE-HAS-CHANGED" else {
                reviewed = ReviewedReplacement(rate, res).asSome
                renderDestinations(rbfDestinationCaption, rbfDestinationRows, boostDestinations(res), showAmounts = true)
                update(res.fee.toMilliSatoshi.asSome, showIssue = false)
              }
            }.run
            case _ => error(new RuntimeException)
          }

          def work(reason: String): Observable[(FeeratePerKw, RBFResponse)] = {
            val workRate = rate
            Rx fromFutureOnIo fromWallet.makeRBFBump(info.tx, workRate).map(workRate -> _)
          }

          override def error(exc: Throwable): Unit = update(feeOpt = None, showIssue = true)
        }

        override def onRateChange: Unit = {
          reviewed = None
          updatePopupButton(getPositiveButton(alert), isEnabled = false)
        }

        private def showRbfErrorDesc(descRes: Int): Unit = UITask {
          reviewed = None
          updatePopupButton(getPositiveButton(alert), isEnabled = false)
          super.update(feeOpt = None, showIssue = false)
          setVis(isVisible = true, rbfIssue)
          rbfIssue.setText(descRes)
        }.run

        override def update(feeOpt: Option[MilliSatoshi], showIssue: Boolean): Unit = UITask {
          if (feeOpt.isEmpty) reviewed = None
          updatePopupButton(getPositiveButton(alert), isEnabled = feeOpt.isDefined)
          setVis(isVisible = false, rbfIssue)
          super.update(feeOpt, showIssue)
        }.run
      }

      def attempt(alert: AlertDialog): Unit = for (replacement <- reviewed) {
        alert.dismiss
        sendReplacement(fromWallet, info, replacement, TxDescription.RBF_BOOST, flow = "boost")
      }

      lazy val alert = {
        val builder = titleBodyAsViewBuilder(getString(tx_rbf_boost_explain).asDefView, body)
        mkCheckForm(attempt, none, builder, dialog_ok, dialog_cancel)
      }

      rbfCurrent.secondItem.setText(currentFee.html)
      feeView.update(feeOpt = None, showIssue = false)
      feeView.customFeerateOption.performClick
      feeView.worker addWork "RBF-INIT-CALL"
    }

    def cancelRBF(info: TxInfo): Unit = LNParams.chainWallets.findByPubKey(info.pubKey) match {
      case None => snack(contentWindow, getString(error_btc_no_wallet).html, dialog_ok, _.dismiss)
      case Some(fromWallet) => doCancelRBF(fromWallet, info)
    }

    def doCancelRBF(fromWallet: ElectrumEclairWallet, info: TxInfo): Unit = {
      val currentFee = WalletApp.denom.parsedWithSign(info.feeSat.toMilliSatoshi, cardOut, cardIn)
      val body = getLayoutInflater.inflate(R.layout.frag_input_rbf, null).asInstanceOf[ScrollView]
      val rbfCurrent = new TwoSidedItem(body.findViewById(R.id.rbfCurrent), getString(tx_rbf_current), new String)
      val rbfIssue = body.findViewById(R.id.rbfIssue).asInstanceOf[TextView]

      val changeKey = Await.result(LNParams.chainWallets.lnWallet.getReceiveAddresses, atMost = 40.seconds)
      val changePubKeyScript = LNParams.addressToPubKeyScript(changeKey.changeAddress)

      val blockTarget = LNParams.feeRates.info.onChainFeeConf.feeTargets.fundingBlockTarget
      val target = LNParams.feeRates.info.onChainFeeConf.feeEstimator.getFeeratePerKw(blockTarget)
      // It is only used in UI thread
      var reviewed = Option.empty[ReviewedReplacement]

      lazy val feeView: FeeView[(FeeratePerKw, RBFResponse)] = new FeeView[(FeeratePerKw, RBFResponse)](FeeratePerByte(target), body) {
        rate = target

        worker = new ThrottledWork[String, (FeeratePerKw, RBFResponse)] {
          def process(reason: String, response: (FeeratePerKw, RBFResponse)): Unit = response._2.result match {
            case Left(ElectrumWallet.PARENTS_MISSING) => showRbfErrorDesc(tx_rbf_err_parents_missing)
            case Left(ElectrumWallet.FOREIGN_INPUTS) => showRbfErrorDesc(tx_rbf_err_foreign_inputs)
            case Left(ElectrumWallet.RBF_DISABLED) => showRbfErrorDesc(tx_rbf_err_rbf_disabled)
            case Left(ElectrumWallet.FORGED_TX) => showRbfErrorDesc(tx_rbf_err_forged)
            case Right(res) => UITask {
              // If a feerate has changed since then this tx is not what a user wants anymore
              if (response._1 != rate) worker addWork "RATE-HAS-CHANGED" else {
                reviewed = ReviewedReplacement(rate, res).asSome
                update(res.fee.toMilliSatoshi.asSome, showIssue = false)
              }
            }.run
            case _ => error(new RuntimeException)
          }

          def work(reason: String): Observable[(FeeratePerKw, RBFResponse)] = {
            val workRate = rate
            Rx fromFutureOnIo fromWallet.makeRBFReroute(info.tx, workRate, changePubKeyScript).map(workRate -> _)
          }

          override def error(exception: Throwable): Unit = update(feeOpt = None, showIssue = true)
        }

        override def onRateChange: Unit = {
          reviewed = None
          updatePopupButton(getPositiveButton(alert), isEnabled = false)
        }

        private def showRbfErrorDesc(descRes: Int): Unit = UITask {
          reviewed = None
          updatePopupButton(getPositiveButton(alert), isEnabled = false)
          super.update(feeOpt = None, showIssue = false)
          setVis(isVisible = true, rbfIssue)
          rbfIssue.setText(descRes)
        }.run

        override def update(feeOpt: Option[MilliSatoshi], showIssue: Boolean): Unit = UITask {
          if (feeOpt.isEmpty) reviewed = None
          updatePopupButton(getPositiveButton(alert), isEnabled = feeOpt.isDefined)
          setVis(isVisible = false, rbfIssue)
          super.update(feeOpt, showIssue)
        }.run
      }

      def attempt(alert: AlertDialog): Unit = for (replacement <- reviewed) {
        alert.dismiss
        sendReplacement(fromWallet, info, replacement, TxDescription.RBF_CANCEL, flow = "cancel")
      }

      lazy val alert = {
        val builder = titleBodyAsViewBuilder(getString(tx_rbf_cancel_explain).asDefView, body)
        mkCheckForm(attempt, none, builder, dialog_ok, dialog_cancel)
      }

      rbfCurrent.secondItem.setText(currentFee.html)
      feeView.update(feeOpt = None, showIssue = false)
      feeView.customFeerateOption.performClick
      feeView.worker addWork "RBF-INIT-CALL"
    }

    // VIEW RELATED

    def collapse[T <: TransactionDetails](item: T): Unit = {
      setVis(isVisible = false, extraInfo)
      extraInfo.removeAllViewsInLayout
      openListItems -= item.identity
      description.setMaxLines(1)
    }

    def expand[T <: TransactionDetails](item: T): Unit = {
      setVis(isVisible = true, extraInfo)
      extraInfo.removeAllViewsInLayout
      openListItems += item.identity
      description.setMaxLines(3)

      item match {
        case info: PaymentInfo =>
          val myFulfills = dangerousHCRevealed(info.fullTag)
          val amount = if (info.isIncoming) info.received else info.sent
          val incomingFSMOpt = LNParams.cm.inProcessors.get(info.fullTag)
          val outgoingFSMOpt = LNParams.cm.opm.data.payments.get(info.fullTag)

          val fiatThen = WalletApp.msatInFiatHuman(info.fiatRateSnapshot, WalletApp.fiatCode, amount, Denomination.formatFiatShort)
          val fiatNow = WalletApp.msatInFiatHuman(LNParams.fiatRates.info.rates, WalletApp.fiatCode, amount, Denomination.formatFiatShort)

          val liveFeePaid = outgoingFSMOpt.map(_.data.usedFee).getOrElse(info.fee)
          val offChainFeePaid = WalletApp.denom.directedWithSign(0L.msat, liveFeePaid, cardOut, cardIn, cardZero, isIncoming = false)
          val shouldDisplayFee = liveFeePaid > 0L.msat && (info.status == PaymentStatus.SUCCEEDED || info.status != PaymentStatus.ABORTED && outgoingFSMOpt.isDefined)
          val shouldRetry = info.status == PaymentStatus.ABORTED && !info.prExt.pr.isExpired && info.description.split.isEmpty && info.description.toSelfPreimage.isEmpty
          val shouldShowPayee = !info.isIncoming && info.description.toSelfPreimage.isEmpty

          addFlowChip(extraInfo, getString(popup_hash) format info.paymentHash.toHex.short, R.drawable.border_green, info.paymentHash.toHex.asSome)
          if (info.isIncoming && myFulfills.nonEmpty) addFlowChip(extraInfo, getString(error_hc_dangerous_state), R.drawable.border_red, _ => self warnDangerousHc info)
          for (txid <- info.description.proofTxid) addFlowChip(extraInfo, getString(popup_proof_stamp), R.drawable.border_yellow, _ => me share getStallingCommits(myFulfills, info) + "\n\n====\n\n" + txid)
          if (shouldShowPayee) addFlowChip(extraInfo, getString(popup_ln_payee) format info.prExt.pr.nodeId.toString.short, R.drawable.border_blue, info.prExt.pr.nodeId.toString.asSome)

          addFlowChip(extraInfo, getString(popup_fiat).format(s"<font color=$cardIn>$fiatNow</font>", fiatThen), R.drawable.border_gray)
          addFlowChip(extraInfo, getString(popup_prior_chain_balance) format WalletApp.denom.parsedWithSign(info.balanceSnapshot, cardIn, cardZero), R.drawable.border_gray)
          if (info.isIncoming && info.status == PaymentStatus.PENDING) addFlowChip(extraInfo, getString(popup_view_invoice), R.drawable.border_blue, _ => self doViewInvoice info)
          if (!info.isIncoming && shouldDisplayFee) addFlowChip(extraInfo, getString(popup_ln_fee).format(offChainFeePaid, ratio(amount, liveFeePaid) + PERCENT), R.drawable.border_gray)
          if (shouldRetry) addFlowChip(extraInfo, getString(popup_retry), R.drawable.border_yellow, _ => retryPayment(LNParams.cm.feeReserve(info.sent), info))

          incomingFSMOpt.filter(info.isActivelyHolding).foreach { fsm =>
            addFlowChip(extraInfo, getString(dialog_accept), R.drawable.border_green, _ => fsm process IncomingPaymentProcessor.CMDReleaseHold)
            addFlowChip(extraInfo, getString(dialog_cancel), R.drawable.border_yellow, _ => fsm process IncomingPaymentProcessor.CMDTimeout)
          }

          for (action <- info.action if info.status == PaymentStatus.SUCCEEDED) {
            def run: Unit = resolveAction(theirPreimage = info.preimage, paymentAction = action)
            addFlowChip(extraInfo, getString(popup_run_action), R.drawable.border_green, _ => run)
          }

          lastInChannelOutgoing.get(info.fullTag).map(_.maxBy(_.cltvExpiry.underlying).cltvExpiry.underlying - LNParams.blockCount.get) match {
            case Some(left) if left > 0 => addFlowChip(extraInfo, WalletApp.app.plurOrZero(left, expiresInBlocks), R.drawable.border_gray)
            case Some(left) if left <= 0 => addFlowChip(extraInfo, expiresInBlocks.head, R.drawable.border_red)
            case None => // Either incoming or not in channels
          }

        case info: TxInfo =>
          val amount = if (info.isIncoming) info.receivedSat.toMilliSatoshi else info.sentSat.toMilliSatoshi
          // Same rule as in wallet: a tx which does not signal RBF (a channel funding tx) can not be replaced, but it can be cancelled if nobody has it
          val signalsRBF = info.tx.txIn.forall(_.sequence <= EclairWallet.OPT_IN_FULL_RBF)
          val canRBF = !info.isIncoming && !info.isDoubleSpent && info.depth < 1 && info.description.rbf.isEmpty && info.description.cpfpOf.isEmpty && signalsRBF
          val canCancelNotSeen = !info.isIncoming && !info.isDoubleSpent && info.description.rbf.isEmpty && info.description.cpfpOf.isEmpty && sentTxStatus(info).contains(SentTx.NOT_SEEN)
          val canCPFP = info.isIncoming && !info.isDoubleSpent && info.depth < 1 && info.description.rbf.isEmpty && info.description.canBeCPFPd
          val isFromSigningWallet = LNParams.chainWallets.findByPubKey(info.pubKey).exists(_.isSigning)
          val isRbfCancel = info.description.rbf.exists(_.mode == TxDescription.RBF_CANCEL)

          val fee = WalletApp.denom.directedWithSign(0L.msat, info.feeSat.toMilliSatoshi, cardOut, cardIn, cardZero, isIncoming = false)
          val fiatNow = WalletApp.msatInFiatHuman(LNParams.fiatRates.info.rates, WalletApp.fiatCode, amount, Denomination.formatFiat)
          val fiatThen = WalletApp.msatInFiatHuman(info.fiatRateSnapshot, WalletApp.fiatCode, amount, Denomination.formatFiat)
          val balanceSnapshot = WalletApp.denom.parsedWithSign(info.balanceSnapshot, cardIn, cardZero)

          addFlowChip(extraInfo, getString(popup_txid) format info.txidString.short, R.drawable.border_green, info.txidString.asSome)
          for (address <- info.description.toAddress) addFlowChip(extraInfo, getString(popup_to_address) format address.short, R.drawable.border_yellow, address.asSome)
          for (nodeId <- info.description.withNodeId) addFlowChip(extraInfo, getString(popup_ln_node) format nodeId.toString.short, R.drawable.border_blue, nodeId.toString.asSome)

          addFlowChip(extraInfo, getString(popup_fiat).format(s"<font color=$cardIn>$fiatNow</font>", fiatThen), R.drawable.border_gray)
          if (info.description.cpfpOf.isEmpty && info.description.rbf.isEmpty) addFlowChip(extraInfo, getString(popup_prior_chain_balance) format balanceSnapshot, R.drawable.border_gray)
          if (!info.isIncoming || isRbfCancel || info.description.cpfpOf.isDefined) addFlowChip(extraInfo, getString(popup_chain_fee) format fee, R.drawable.border_gray)

          if (sentTxStatus(info) contains SentTx.NOT_SEEN) addFlowChip(extraInfo, getString(tx_send_again), R.drawable.border_yellow, _ => self sendAgain info)
          if (isFromSigningWallet && canCPFP) addFlowChip(extraInfo, getString(dialog_boost), R.drawable.border_yellow, _ => self boostCPFP info)
          if (isFromSigningWallet && (canRBF || canCancelNotSeen)) addFlowChip(extraInfo, getString(dialog_cancel), R.drawable.border_yellow, _ => self cancelRBF info)
          if (isFromSigningWallet && canRBF) addFlowChip(extraInfo, getString(dialog_boost), R.drawable.border_yellow, _ => self boostRBF info)

        case info: RelayedPreimageInfo =>
          val relayedHuman = WalletApp.denom.parsedWithSign(info.relayed, cardIn, cardZero)
          addFlowChip(extraInfo, getString(popup_hash) format info.paymentHashString.short, R.drawable.border_green)
          addFlowChip(extraInfo, getString(stats_item_relayed) format relayedHuman, R.drawable.border_gray)

        case _ =>
          // Do nothing
      }
    }

    def updateDetails: Unit = currentDetails match {
      // Reusing the same view to speed the list up

      case info: RelayedPreimageInfo =>
        setVisMany(false -> labelIcon, false -> detailsAndStatus, true -> nonLinkContainer, false -> linkContainer)
        meta.setText(WalletApp.app.when(info.date, WalletApp.app.dateFormat).html)
        nonLinkContainer setBackgroundResource paymentBackground(info.fullTag)
        amount.setText(incoming(info.earned).html)
        setVisibleIcon(id = R.id.lnRouted)
        swipeWrap.setLockDrag(true)

      case info: TxInfo =>
        statusIcon setImageResource txStatusIcon(info)
        nonLinkContainer setBackgroundResource R.drawable.border_gray
        setVisMany(info.description.label.isDefined -> labelIcon, true -> detailsAndStatus, true -> nonLinkContainer, false -> linkContainer, false -> removeItem)
        amount.setText(WalletApp.denom.directedWithSign(info.receivedSat.toMilliSatoshi, info.sentSat.toMilliSatoshi, cardOut, cardIn, cardZero, info.isIncoming).html)
        description.setText(info.description.label getOrElse txDescription(info).html)
        swipeWrap.setLockDrag(false)
        setTxTypeIcon(info)
        setTxMeta(info)

      case info: PaymentInfo =>
        statusIcon setImageResource paymentStatusIcon(info)
        nonLinkContainer setBackgroundResource paymentBackground(info.fullTag)
        if (info.isIncoming) setIncomingPaymentMeta(info) else setOutgoingPaymentMeta(info)
        if (info.isIncoming) setVisibleIcon(R.id.lnIncoming) else setVisibleIcon(R.id.lnOutgoing)
        setVisMany(info.description.label.isDefined -> labelIcon, true -> detailsAndStatus, true -> nonLinkContainer, false -> linkContainer, true -> removeItem)
        amount.setText(WalletApp.denom.directedWithSign(info.received, info.sent, cardOut, cardIn, cardZero, info.isIncoming).html)
        description.setText(paymentDescription(info).html)
        swipeWrap.setLockDrag(false)

      case info: DelayedRefunds =>
        setVisMany(false -> labelIcon, true -> detailsAndStatus, true -> nonLinkContainer, false -> linkContainer)
        nonLinkContainer setBackgroundResource R.drawable.border_gray
        statusIcon setImageResource R.drawable.baseline_feedback_24
        amount.setText(incoming(info.totalAmount).html)
        meta.setText(getString(delayed_pending).html)
        description.setText(delayed_refunding)
        setVisibleIcon(id = R.id.lnBtc)
        swipeWrap.setLockDrag(true)

      case info: LNUrlPayLink =>
        marketInfo.setText(marketLinkCaption(info).html)
        marketInfo.setCompoundDrawablesWithIntrinsicBounds(marketLinkIcon(info), null, null, null)
        setVisMany(info.imageBytes.isDefined -> linkImageWrap, info.description.label.isDefined -> marketLabel)
        setVisMany(false -> labelIcon, true -> linkContainer, false -> nonLinkContainer, true -> removeItem)
        linkContainer setBackgroundResource paymentBackground(info.description.fullTag)
        info.imageBytes.map(payLinkImageMemo.get).foreach(linkImage.setImageBitmap)
        info.description.label.foreach(marketLabel.setText)
        swipeWrap.setLockDrag(false)
      }

    def setVisibleIcon(id: Int): Unit = if (lastVisibleIconId != id) {
      iconMap.get(lastVisibleIconId).foreach(_ setVisibility View.GONE)
      iconMap.get(id).foreach(_ setVisibility View.VISIBLE)
      lastVisibleIconId = id
    }

    def marketLinkCaption(info: LNUrlPayLink): String = info.payMetaData match {
      case Success(payMeta) if payMeta.identities.nonEmpty => payMeta.identities.head
      case Success(payMeta) if payMeta.emails.nonEmpty => payMeta.emails.head
      case _ => info.payLink.get.warnUri
    }

    def marketLinkIcon(info: LNUrlPayLink): Drawable = info.payMetaData match {
      case Success(payMeta) if payMeta.identities.nonEmpty => getDrawable(R.drawable.baseline_perm_identity_18)
      case Success(payMeta) if payMeta.emails.nonEmpty => getDrawable(R.drawable.baseline_alternate_email_18)
      case _ => getDrawable(R.drawable.baseline_language_18)
    }

    // TX helpers

    def txDescription(transactionInfo: TxInfo): String = transactionInfo.description match {
      case _ if transactionInfo.description.cpfpOf.isDefined => getString(tx_description_cpfp)
      case _ if transactionInfo.description.rbf.exists(_.mode == TxDescription.RBF_BOOST) => getString(tx_description_rbf_boost)
      case _ if transactionInfo.description.rbf.exists(_.mode == TxDescription.RBF_CANCEL) => getString(tx_description_rbf_cancel)
      case plain: PlainTxDescription => plain.toAddress.map(_.short) getOrElse getString(tx_btc)
      case _: ChanRefundingTxDescription => getString(tx_description_refunding)
      case _: HtlcClaimTxDescription => getString(tx_description_htlc_claiming)
      case _: ChanFundingTxDescription => getString(tx_description_funding)
      case _: OpReturnTxDescription => getString(tx_description_op_return)
      case _: PenaltyTxDescription => getString(tx_description_penalty)
    }

    def setTxTypeIcon(info: TxInfo): Unit = info.description match {
      case _ if info.description.cpfpOf.isDefined => setVisibleIcon(id = R.id.btcInBoosted)
      case _ if info.description.rbf.exists(_.mode == TxDescription.RBF_BOOST) => setVisibleIcon(id = R.id.btcOutBoosted)
      case _ if info.description.rbf.exists(_.mode == TxDescription.RBF_CANCEL) => setVisibleIcon(id = R.id.btcOutCancelled)
      case _: PlainTxDescription if info.isIncoming => setVisibleIcon(id = R.id.btcIncoming)
      case _: OpReturnTxDescription => setVisibleIcon(id = R.id.btcOutgoing)
      case _: ChanRefundingTxDescription => setVisibleIcon(id = R.id.lnBtc)
      case _: ChanFundingTxDescription => setVisibleIcon(id = R.id.btcLn)
      case _: HtlcClaimTxDescription => setVisibleIcon(id = R.id.lnBtc)
      case _: PenaltyTxDescription => setVisibleIcon(id = R.id.lnBtc)
      case _ => setVisibleIcon(id = R.id.btcOutgoing)
    }

    def txStatusIcon(info: TxInfo): Int = {
      if (info.isConfirmed) R.drawable.baseline_done_24
      else if (info.isDoubleSpent) R.drawable.baseline_block_24
      else if (info.depth < 1 && sentTxStatus(info).contains(SentTx.NOT_SEEN)) R.drawable.baseline_feedback_24
      else R.drawable.baseline_hourglass_empty_24
    }

    // It is only known for txs which are sent from here and are not in a block yet
    def sentTxStatus(info: TxInfo): Option[Int] = for {
      wallet <- LNParams.chainWallets.findByPubKey(info.pubKey)
      sent <- wallet.info.sentTxs.find(_.tx.txid == info.txid)
    } yield sent.status

    def setTxMeta(info: TxInfo): Unit = {
      if (info.isDoubleSpent) meta setText getString(tx_state_double_spent).html
      else if (info.isConfirmed) meta setText WalletApp.app.when(info.date, WalletApp.app.dateFormat).html
      else if (info.depth > 0) meta setText getString(tx_state_confs).format(info.depth, LNParams.minDepthBlocks).html
      else sentTxStatus(info) match {
        case Some(SentTx.CHECKING) => meta setText tx_state_checking
        case Some(SentTx.NOT_SEEN) => meta setText tx_state_not_seen
        case Some(SentTx.SEEN) => meta setText tx_state_seen
        case _ => meta setText pctCollected.head
      }
    }

    // LN helpers

    def paymentDescription(info: PaymentInfo): String = {
      val finalText = info.description.label.orElse(info.description.externalInfo).getOrElse(lnDefTitle)
      info.description.split.map(split => lnSplitNotice.format(split.sentRatio) + finalText).getOrElse(finalText)
    }

    def setIncomingPaymentMeta(info: PaymentInfo): Unit = {
      val fsmOpt = LNParams.cm.inProcessors.get(info.fullTag)
      val fsmReceiving = fsmOpt.exists(_.state == IncomingPaymentProcessor.RECEIVING)
      if (fsmOpt exists info.isActivelyHolding) meta setText s"<b>${fsmOpt.get.secondsLeft}</b> sec".html // Show how many seconds left until cancel
      else if (fsmOpt.isDefined && PaymentStatus.SUCCEEDED == info.status) meta setText pctCollected.last.html // Preimage is revealed but we are not done yet
      else if (fsmOpt.isEmpty && PaymentStatus.SUCCEEDED == info.status) meta setText WalletApp.app.when(info.date, WalletApp.app.dateFormat).html // Payment has been cleared
      else if (fsmReceiving && PaymentStatus.PENDING == info.status) meta setText WalletApp.app.plurOrZero(info.ratio(fsmOpt.get), pctCollected).html // Actively collecting parts
      else meta setText pctCollected.head
    }

    def setOutgoingPaymentMeta(info: PaymentInfo): Unit = {
      val activeParts = lastInChannelOutgoing.getOrElse(info.fullTag, Nil).size
      val isPendingOrBeingSent = PaymentStatus.PENDING == info.status || activeParts > 0
      if (isPendingOrBeingSent) meta setText WalletApp.app.plurOrZero(activeParts, partsInFlight).html
      else meta setText WalletApp.app.when(info.date, WalletApp.app.dateFormat).html
    }

    def paymentStatusIcon(info: PaymentInfo): Int = {
      if (PaymentStatus.SUCCEEDED == info.status) R.drawable.baseline_done_24
      else if (PaymentStatus.ABORTED == info.status) R.drawable.baseline_block_24
      else if (LNParams.cm.inProcessors.get(info.fullTag) exists info.isActivelyHolding) R.drawable.baseline_feedback_24
      else R.drawable.baseline_hourglass_empty_24
    }

    def paymentBackground(fullTag: FullPaymentTag): Int = {
      if (dangerousHCRevealed(fullTag).nonEmpty) R.drawable.border_red
      else if (LNParams.cm.opm.data.payments contains fullTag) R.drawable.border_blue // An active outgoing FSM is present for this tag
      else if (LNParams.cm.inProcessors contains fullTag) R.drawable.border_blue // An active incoming FSM is present for this tag
      else if (lastInChannelOutgoing contains fullTag) R.drawable.border_blue // Payments in channel are present for this tag
      else R.drawable.border_gray
    }
  }

  // LIST CAPTION CLASS

  class WalletCardsViewHolder {
    val view: LinearLayout = getLayoutInflater.inflate(R.layout.frag_wallet_cards, null).asInstanceOf[LinearLayout]
    val recoveryPhrase: TextView = view.findViewById(R.id.recoveryPhraseWarning).asInstanceOf[TextView]
    val defaultHeader: LinearLayout = view.findViewById(R.id.defaultHeader).asInstanceOf[LinearLayout]

    val totalBalance: TextView = view.findViewById(R.id.totalBalance).asInstanceOf[TextView]
    val totalFiatBalance: TextView = view.findViewById(R.id.totalFiatBalance).asInstanceOf[TextView]
    val fiatUnitPriceAndChange: TextView = view.findViewById(R.id.fiatUnitPriceAndChange).asInstanceOf[TextView]

    val communityTeaser: TextView = view.findViewById(R.id.communityTeaser).asInstanceOf[TextView]
    val offlineIndicator: TextView = view.findViewById(R.id.offlineIndicator).asInstanceOf[TextView]
    val chainSyncIndicator: TextView = view.findViewById(R.id.chainSyncIndicator).asInstanceOf[TextView]
    val lnSyncIndicator: InvertedTextProgressbar = view.findViewById(R.id.lnSyncIndicator).asInstanceOf[InvertedTextProgressbar]
    val torIndicator: TextView = view.findViewById(R.id.torIndicator).asInstanceOf[TextView]

    val usdCard: CardView = view.findViewById(R.id.usdCard).asInstanceOf[CardView]
    val eurCard: CardView = view.findViewById(R.id.eurCard).asInstanceOf[CardView]

    val totalLightningBalance: TextView = view.findViewById(R.id.totalLightningBalance).asInstanceOf[TextView]
    val totalUsdBalance: TextView = view.findViewById(R.id.totalUsdBalance).asInstanceOf[TextView]
    val totalEurBalance: TextView = view.findViewById(R.id.totalEurBalance).asInstanceOf[TextView]
    val channelStateIndicators: RelativeLayout = view.findViewById(R.id.channelStateIndicators).asInstanceOf[RelativeLayout]
    val channelStateIndicatorsUsd: RelativeLayout = view.findViewById(R.id.channelStateIndicatorsUsd).asInstanceOf[RelativeLayout]
    val channelStateIndicatorsEur: RelativeLayout = view.findViewById(R.id.channelStateIndicatorsEur).asInstanceOf[RelativeLayout]
    val channelIndicator: ChannelIndicatorLine = view.findViewById(R.id.channelIndicator).asInstanceOf[ChannelIndicatorLine]
    val channelIndicatorUsd: ChannelIndicatorLine = view.findViewById(R.id.channelIndicatorUsd).asInstanceOf[ChannelIndicatorLine]
    val channelIndicatorEur: ChannelIndicatorLine = view.findViewById(R.id.channelIndicatorEur).asInstanceOf[ChannelIndicatorLine]
    val lnBalanceFiat: TextView = view.findViewById(R.id.lnBalanceFiat).asInstanceOf[TextView]
    val lnBalanceFiatUsd: TextView = view.findViewById(R.id.lnBalanceFiatUsd).asInstanceOf[TextView]
    val lnBalanceFiatEur: TextView = view.findViewById(R.id.lnBalanceFiatEur).asInstanceOf[TextView]

    val inFlightIncoming: TextView = view.findViewById(R.id.inFlightIncoming).asInstanceOf[TextView]
    val inFlightOutgoing: TextView = view.findViewById(R.id.inFlightOutgoing).asInstanceOf[TextView]
    val inFlightRelayed: TextView = view.findViewById(R.id.inFlightRelayed).asInstanceOf[TextView]
    val addChannelTip: ImageView = view.findViewById(R.id.addChannelTip).asInstanceOf[ImageView]

    val listCaption: RelativeLayout = view.findViewById(R.id.listCaption).asInstanceOf[RelativeLayout]
    val toggleGroup: MaterialButtonToggleGroup = view.findViewById(R.id.toggleGroup).asInstanceOf[MaterialButtonToggleGroup]
    val lightningPayments: MaterialButton = view.findViewById(R.id.lightningPayments).asInstanceOf[MaterialButton]
    val bitcoinPayments: MaterialButton = view.findViewById(R.id.bitcoinPayments).asInstanceOf[MaterialButton]
    val relayedPayments: MaterialButton = view.findViewById(R.id.relayedPayments).asInstanceOf[MaterialButton]
    val payMarketLinks: MaterialButton = view.findViewById(R.id.payMarketLinks).asInstanceOf[MaterialButton]

    val minimizeView: ImageButton = view.findViewById(R.id.minimizeView).asInstanceOf[ImageButton]
    val maximizeView: ImageButton = view.findViewById(R.id.maximizeView).asInstanceOf[ImageButton]
    val searchField: EditText = view.findViewById(R.id.searchField).asInstanceOf[EditText]
    // This means search is off at start
    searchField.setTag(false)

    val chainCards: ChainWalletCards = new ChainWalletCards(me) {
      val holder: LinearLayout = view.findViewById(R.id.chainCardsContainer).asInstanceOf[LinearLayout]
      override def onCoinControlTap(wallet: ElectrumEclairWallet): Unit = goToWithValue(ClassNames.coinControlActivityClass, wallet)

      override def onWalletTap(wallet: ElectrumEclairWallet): Unit =
        if (wallet.isBuiltIn) goToWithValue(ClassNames.qrChainActivityClass, wallet)
        else if (wallet.isSigning) bringLegacyWalletMenuSpendOptions(wallet)
        else goToWithValue(ClassNames.qrChainActivityClass, wallet)

      override def onLabelTap(wallet: ElectrumEclairWallet): Unit = {
        val (container, extraInputLayout, extraInput) = singleInputPopup
        val builder = titleBodyAsViewBuilder(title = null, body = container)
        mkCheckForm(proceed, none, builder, dialog_ok, dialog_cancel)
        extraInputLayout.setHint(dialog_set_label)
        showKeys(extraInput)

        def proceed(alert: AlertDialog): Unit = runAnd(alert.dismiss) {
          val withnewLabel: ElectrumEclairWallet => WalletExt = LNParams.chainWallets.withNewLabel(extraInput.getText.toString)
          LNParams.chainWallets.findByPubKey(wallet.ewt.xPub.publicKey).map(withnewLabel).foreach(resetChainCards)
        }
      }

      override def onRemoveTap(wallet: ElectrumEclairWallet): Unit = {
        def proceed: Unit = LNParams.chainWallets.findByPubKey(wallet.ewt.xPub.publicKey).map(LNParams.chainWallets.withoutWallet).foreach(resetChainCards)
        mkCheckForm(alert => runAnd(alert.dismiss)(proceed), none, new AlertDialog.Builder(me).setMessage(confirm_remove_item), dialog_ok, dialog_cancel)
      }
    }

    // Recent payments allow the Telegram badge, it also needs WalletApp.showCommunity
    var communityTeaserAllowed: Boolean = false

    def updateLnSyncProgress(total: Int, left: Int): Unit = UITask {
      lnSyncIndicator.setMaxProgress(total).setMinProgress(0).setProgress(total - left)
      setStatusVis(isVisible = true, lnSyncIndicator)
    }.run

    def setStatusVis(isVisible: Boolean, statusBadge: View): Unit = {
      setVis(isVisible, statusBadge)
      updateCommunityTeaser
    }

    def updateCommunityTeaser: Unit = {
      // Telegram badge has the lowest priority: with two status badges there is no space for it
      val statusBadges = List(offlineIndicator, chainSyncIndicator, lnSyncIndicator, torIndicator).count(_.getVisibility == View.VISIBLE)
      setVis(communityTeaserAllowed && WalletApp.showCommunity && statusBadges < 2, communityTeaser)
    }

    def resetChainCards(ext1: WalletExt): Unit = {
      // Remove all existing cards and place new ones
      LNParams.synchronized(LNParams.chainWallets = ext1)
      chainCards.holder.removeAllViewsInLayout
      chainCards.init(ext1.wallets)
      updateView
    }

    def updateView: Unit = {
      val allChannels = LNParams.cm.allBtc.values.take(8)
      val usdChannels = LNParams.cm.fiatUsd.values.take(8)
      val eurChannels = LNParams.cm.fiatEur.values.take(8)

      val lnBalance = Channel.totalBalance(LNParams.cm.allBtc.values.map(_._1))
      val lnBalanceUsd = LNParams.cm.fiatUsd.values.map(_._2.fiatValue).sum
      val lnBalanceUsdSats = LNParams.cm.fiatUsd.values.map(_._1.data.ourBalance).sum
      val lnBalanceEur = LNParams.cm.fiatEur.values.map(_._2.fiatValue).sum
      val lnBalanceEurSats = LNParams.cm.fiatEur.values.map(_._1.data.ourBalance).sum

      val localInCount = LNParams.cm.inProcessors.count { case (fullTag, _) => fullTag.tag == PaymentTagTlv.FINAL_INCOMING }
      val trampolineCount = LNParams.cm.inProcessors.count { case (fullTag, _) => fullTag.tag == PaymentTagTlv.TRAMPLOINE_ROUTED }
      val localOutCount = LNParams.cm.opm.data.payments.count { case (fullTag, _) => fullTag.tag == PaymentTagTlv.LOCALLY_SENT }

      val change = LNParams.fiatRates.info.pctDifference(WalletApp.fiatCode).map(_ + "<br>").getOrElse(new String)
      val unitRate = WalletApp.msatInFiatHuman(LNParams.fiatRates.info.rates, WalletApp.fiatCode, 100000000000L.msat, Denomination.formatFiatShort)

      TransitionManager.beginDelayedTransition(defaultHeader)
      fiatUnitPriceAndChange.setText(s"<small>$change</small>$unitRate".html)
      totalFiatBalance.setText(WalletApp.currentMsatInFiatHuman(BaseActivity.totalBalance).html)
      totalBalance.setText(WalletApp.denom.parsedWithSign(BaseActivity.totalBalance, cardIn, totalZero).html)

      // Lightning Network
      totalLightningBalance.setText(WalletApp.denom.parsedWithSign(lnBalance, cardIn, lnCardZero).html)
      lnBalanceFiat.setText(WalletApp currentMsatInFiatHuman lnBalance)
      channelIndicator.createIndicators(allChannels.map(_._1).toArray)

      // USD Fiat channel
      totalUsdBalance.setText(fiatOrNothing(lnBalanceUsd, cardIn, Ticker.USD_TICKER.tag).html)
      lnBalanceFiatUsd.setText(WalletApp currentMsatInFiatHuman lnBalanceUsdSats)
      channelIndicatorUsd.createIndicators(usdChannels.map(_._1).toArray)

      // EUR Fiat channel
      totalEurBalance.setText(fiatOrNothing(lnBalanceEur, cardIn, Ticker.EUR_TICKER.tag).html)
      lnBalanceFiatEur.setText(WalletApp currentMsatInFiatHuman lnBalanceEurSats)
      channelIndicatorEur.createIndicators(eurChannels.map(_._1).toArray)

      setVisMany(allChannels.nonEmpty -> channelStateIndicators,
        allChannels.nonEmpty -> totalLightningBalance,
        allChannels.isEmpty -> addChannelTip,
        usdChannels.nonEmpty -> usdCard,
        eurChannels.nonEmpty -> eurCard)

      // We have updated chain wallet balances at this point because listener in WalletApp gets called first
      chainCards.update(LNParams.chainWallets.wallets)

      val hideAll = localInCount + trampolineCount + localOutCount == 0
      inFlightIncoming setAlpha { if (hideAll) 0F else if (localInCount > 0) 1F else 0.3F }
      inFlightOutgoing setAlpha { if (hideAll) 0F else if (localOutCount > 0) 1F else 0.3F }
      inFlightRelayed setAlpha { if (hideAll) 0F else if (trampolineCount > 0) 1F else 0.3F }
      setVis(isVisible = hideAll, lnBalanceFiat)

      inFlightIncoming.setText(localInCount.toString)
      inFlightOutgoing.setText(localOutCount.toString)
      inFlightRelayed.setText(trampolineCount.toString)
    }
  }

  private def fiatOrNothing(amt: Double, mainColor: String, sign: String): String = {
    if (0.0 != amt) {
      val fmt: DecimalFormat = new DecimalFormat("###,###,###.##")
      fmt.setDecimalFormatSymbols(Denomination.symbols)

      s"<font color=$mainColor>" + fmt.format(amt) + "</font>" + "\u00A0" + sign
    }
    else getString(chan_nothing)
  }
  // LISTENERS

  private var stateSubscription = Option.empty[Subscription]
  private var statusSubscription = Option.empty[Subscription]
  private var inFinalizedSubscription = Option.empty[Subscription]

  private val chainListener = new WalletEventsListener {
    override def onChainMasterSelected(event: InetSocketAddress): Unit = UITask {
      TransitionManager.beginDelayedTransition(walletCards.defaultHeader)
      walletCards.setStatusVis(isVisible = false, walletCards.offlineIndicator)
    }.run

    override def onChainDisconnected: Unit = UITask {
      walletCards.setStatusVis(isVisible = true, walletCards.offlineIndicator)
    }.run

    override def onChainSyncStarted(localTip: Long, remoteTip: Long): Unit = UITask {
      walletCards.setStatusVis(isVisible = remoteTip - localTip > 2016 * 4, walletCards.chainSyncIndicator)
    }.run

    override def onChainSyncEnded(localTip: Long): Unit = UITask {
      walletCards.setStatusVis(isVisible = false, walletCards.chainSyncIndicator)
    }.run

    override def onWalletReady(event: WalletReady): Unit = {
      ChannelMaster.next(ChannelMaster.statusUpdateStream)
      ChannelMaster.next(ChannelMaster.txDbStream)
    }

    override def onTransactionNotSeen(event: TransactionNotSeen): Unit = UITask {
      val reason = event.reason.map(text => "\n\n" + getString(tx_not_seen_reason).format(text)).getOrElse(new String)
      showPlainBackendMessage(getString(tx_not_seen_explain).format(event.tx.txid.toHex) + reason)
    }.run

    override def onTransactionRejected(event: TransactionRejected): Unit = UITask {
      showPlainBackendMessage(getString(tx_rejected_explain).format(event.tx.txid.toHex) + "\n\n" + getString(tx_not_seen_reason).format(event.reason))
    }.run
  }

  private val fiatRatesListener = new FiatRatesListener {
    def onFiatRates(rates: FiatRatesInfo): Unit = UITask(walletCards.updateView).run
  }

  private val extraOutgoingListener = new OutgoingPaymentListener {
    override def wholePaymentFailed(data: OutgoingPaymentSenderData): Unit = UITask {
      val assistedShortIds = data.cmd.assistedEdges.map(_.updExt.update.shortChannelId)
      val isIncompleteGraph = LNParams.cm.pf.data.channels.isEmpty || LNParams.cm.pf.syncMaster.isDefined
      val canIncreaseFee = data.cmd.split.myPart + data.cmd.totalFeeReserve * 2 <= LNParams.cm.maxSendable(LNParams.cm.all.values)

      val warnNoRouteFound = data.failures.exists { case lf: LocalFailure => lf.status == PaymentFailure.NO_ROUTES_FOUND case _ => false }
      val warnPayeeOffline = data.failures.exists { case rf: RemoteFailure if rf.packet.failureMessage == UnknownNextPeer => assistedShortIds.contains(rf.originShortChanId) case _ => false }

      val bld = new AlertDialog.Builder(me).setMessage(ln_fee_expensive_omitted)
      def retryWithIncreasedFee(alert: AlertDialog): Unit = runAnd(alert.dismiss) {
        paymentInfos.find(_.paymentHash == data.cmd.fullTag.paymentHash) foreach { info =>
          retryPayment(feeReserve = data.cmd.totalFeeReserve * 2, info)
        }
      }

      if (isIncompleteGraph && warnNoRouteFound) snack(contentWindow, getString(ln_sync_not_complete), dialog_ok, _.dismiss)
      else if (warnPayeeOffline && warnNoRouteFound) snack(contentWindow, getString(ln_payee_likely_offline), dialog_ok, _.dismiss)
      else if (canIncreaseFee && warnNoRouteFound) mkCheckForm(retryWithIncreasedFee, none, bld, dialog_ok, dialog_cancel)
    }.run

    override def gotFirstPreimage(data: OutgoingPaymentSenderData, fulfill: RemoteFulfill): Unit = UITask {
      val actionOpt = paymentInfos.find(_.paymentHash == fulfill.ourAdd.paymentHash).flatMap(_.action)
      for (paymentAction <- actionOpt) resolveAction(fulfill.theirPreimage, paymentAction)
      Vibrator.vibrate
    }.run
  }

//  private val externalPaymentListener = new ExternalPaymentListener {
//    override def onPaymentRequest(description: String, invoice: PaymentRequest): Unit = {
//      val invoiceStr = PaymentRequest.write(invoice)
//      runInFutureProcessOnUI(InputParser recordValue invoiceStr, _ => nothingUsefulTask.run)(_ => me checkExternalData noneRunnable)
//    }
//  }

  // NFC

  def readEmptyNdefMessage: Unit = nothingUsefulTask.run
  def readNonNdefMessage: Unit = nothingUsefulTask.run
  def onNfcStateChange(ok: Boolean): Unit = none
  def onNfcFeatureNotFound: Unit = none
  def onNfcStateDisabled: Unit = none
  def onNfcStateEnabled: Unit = none

  def readNdefMessage(nfcMessage: Message): Unit = runInFutureProcessOnUI(InputParser recordValue ndefMessageString(nfcMessage), _ => readEmptyNdefMessage)(_ => me checkExternalData noneRunnable)

  // Chan exceptions

  override def onException: PartialFunction[Malfunction, Unit] = {
    case (CMDException(_, _: CMD_CLOSE), _, _: HasNormalCommitments) => // Swallow this specific error here, it will be displayed on StatActivity
    case (CMDException(_, _: CMD_HOSTED_STATE_OVERRIDE), _, _: HostedCommits) => // Swallow this specific error here, it will be displayed on StatActivity
    case (error: ChannelTransitionFail, _, data: HasNormalCommitments) => chanError(data.channelId, getString(error_channel_closed).format(error.toString), data.commitments.remoteInfo)
    case (error: ChannelTransitionFail, _, hc: HostedCommits) if hc.error.isEmpty => chanError(hc.channelId, getString(error_channel_suspended).format(error.toString), hc.remoteInfo)
    case (RemoteErrorException(details), _, data: HasNormalCommitments) => chanError(data.channelId, getString(error_channel_remote).format(details), data.commitments.remoteInfo)
    case (RemoteErrorException(details), _, hc: HostedCommits) if hc.error.isEmpty => chanError(hc.channelId, getString(error_channel_remote).format(details), hc.remoteInfo)
    case (error, _, data: HasNormalCommitments) => chanError(data.channelId, error.stackTraceAsString, data.commitments.remoteInfo)
    case (error, _, hc: HostedCommits) => chanError(hc.channelId, error.stackTraceAsString, hc.remoteInfo)
  }

  // Lifecycle methods

  override def onResume: Unit = {
    // Tor service could have been stopped in background
    try LNParams.connectionProvider.notifyAppAvailable catch none
    try checkExternalData(noneRunnable) catch none
    try Rx.ioQueue.foreach(_ => refreshPendingTxStatuses, none) catch none
    try LNParams.fiatRates.updateIfStale catch none
    super.onResume
  }

  override def onDestroy: Unit = {
    stateSubscription.foreach(_.unsubscribe)
    statusSubscription.foreach(_.unsubscribe)
    inFinalizedSubscription.foreach(_.unsubscribe)

    try LNParams.chainWallets.catcher ! WalletEventsCatcher.Remove(chainListener) catch none
    try for (channel <- LNParams.cm.all.values) channel.listeners -= me catch none
    try LNParams.cm.localPaymentListeners remove extraOutgoingListener catch none
    try LNParams.fiatRates.listeners -= fiatRatesListener catch none
    try LNParams.cm.pf.listeners -= me catch none
    super.onDestroy
  }

  override def onBackPressed: Unit = if (isSearchOn) rmSearch(null) else super.onBackPressed

  // Getting graph sync status and our peer announcements

  override def process(reply: Any): Unit = reply match {
    case na: NodeAnnouncement => for (info <- na.toRemoteInfo) LNParams.cm.all.values.foreach(_ process info)
    case PathFinder.CMDResync => walletCards.updateLnSyncProgress(total = 1000, left = 1000)
    case prd: PureRoutingData => walletCards.updateLnSyncProgress(prd.queriesTotal, prd.queriesLeft)
    case _: SyncMaster | GraphSyncFailed => UITask(walletCards.setStatusVis(isVisible = false, walletCards.lnSyncIndicator)).run
    case _ => // Do nothing
  }

  override def onActivityResult(requestCode: Int, resultCode: Int, resultData: Intent): Unit = {
    if (requestCode == BACKUP_DIRECTORY_REQUEST_CODE && resultCode == Activity.RESULT_OK && resultData != null) {
      LocalBackup.saveChosenDirectory(me, resultData.getData)
      WalletApp.backupSaveWorker.replaceWork(true)
    } else super.onActivityResult(requestCode, resultCode, resultData)
  }

  override def checkExternalData(whenNone: Runnable): Unit = InputParser.checkAndMaybeErase {
    case bitcoinUri: BitcoinUri if Try(LNParams addressToPubKeyScript bitcoinUri.address).isSuccess =>

      if (LNParams.chainWallets.usableWallets.size == 1) {
        // We have a single built-in wallet, no need to choose
        bringSendBitcoinPopup(bitcoinUri, LNParams.chainWallets.lnWallet)
      } else bringChainWalletChooser(me titleViewFromUri bitcoinUri) { wallet =>
        // We have wallet candidates to spend from here
        bringSendBitcoinPopup(bitcoinUri, wallet)
      }

    case a2a: MultiAddressParser.AddressToAmount =>
      val dustAmount = a2a.values.secondItems.find(amount => LNParams.chainWallets.params.dustLimit > amount)
      val badAddress = a2a.values.firstItems.find(address => Try(LNParams addressToPubKeyScript address).isFailure)

      if (dustAmount.nonEmpty) {
        val minimum = LNParams.chainWallets.params.dustLimit.toLong
        onFail(s"Incorrect amount=${dustAmount.get.toLong}, minimum=$minimum")
      } else if (badAddress.nonEmpty) {
        onFail(s"Incorrect Bitcoin address=${badAddress.get}")
      } else if (LNParams.chainWallets.usableWallets.size == 1) {
        // We have a single built-in wallet, no need to choose one
        bringSendMultiBitcoinPopup(a2a, LNParams.chainWallets.lnWallet)
      } else bringChainWalletChooser(me getString dialog_send_btc_many) { wallet =>
        // We have wallet candidates to spend from here
        bringSendMultiBitcoinPopup(a2a, wallet)
      }

    case info: RemoteNodeInfo =>
      // In case if IP address has changed
      LNParams.cm.all.values.foreach(_ process info)
      goTo(ClassNames.remotePeerActivityClass)

    case prExt: PaymentRequestExt =>
      lnSendGuard(prExt, contentWindow) {
        case Some(origAmount) if prExt.splits.nonEmpty =>
          new OffChainSender(maxSendable = LNParams.cm.maxSendable(LNParams.cm.all.values).min(prExt.splitLeftover * 2), minSendable = LNParams.minPayment) {
            override def isNeutralEnabled: Boolean = manager.resultMsat >= minSendable && manager.resultMsat < prExt.splitLeftover - minSendable
            override def isPayEnabled: Boolean = manager.resultMsat >= prExt.splitLeftover && manager.resultMsat <= maxSendable
            override def neutral(alert: AlertDialog): Unit = proceedSplit(prExt, origAmount, alert)

            override def send(alert: AlertDialog): Unit = {
              val cmd = LNParams.cm.makeSendCmd(prExt, LNParams.cm.all.values.toList, LNParams.cm.feeReserve(manager.resultMsat), manager.resultMsat).modify(_.split.totalSum).setTo(origAmount)
              val pd = PaymentDescription(cmd.split.asSome, label = manager.resultExtraInput, semanticOrder = None, invoiceText = prExt.descriptionOpt getOrElse new String)
              replaceOutgoingPayment(prExt, pd, action = None, sentAmount = cmd.split.myPart)
              LNParams.cm.localSend(cmd)
              alert.dismiss
            }

            override val alert: AlertDialog = {
              val title = new TitleView(getString(dialog_split_ln) format prExt.brDescription)
              val builder = titleBodyAsViewBuilder(title.asColoredView(R.color.cardLightning), manager.content)
              addFlowChip(title.flow, getString(dialog_ln_requested) format WalletApp.denom.parsedWithSign(origAmount, cardIn, cardZero), R.drawable.border_blue)
              addFlowChip(title.flow, getString(dialog_ln_left) format WalletApp.denom.parsedWithSign(prExt.splitLeftover, cardIn, cardZero), R.drawable.border_blue)
              mkCheckFormNeutral(send, none, neutral, builder, dialog_ok, dialog_cancel, dialog_split)
            }

            // Prefill with what's left to pay
            manager.updateText(prExt.splitLeftover)
          }

        case Some(origAmount) =>
          new OffChainSender(maxSendable = LNParams.cm.maxSendable(LNParams.cm.all.values).min(origAmount * 2), minSendable = LNParams.minPayment) {
            override def isNeutralEnabled: Boolean = manager.resultMsat >= minSendable && manager.resultMsat < origAmount - minSendable
            override def isPayEnabled: Boolean = manager.resultMsat >= origAmount && manager.resultMsat <= maxSendable
            override def neutral(alert: AlertDialog): Unit = proceedSplit(prExt, origAmount, alert)
            override def send(alert: AlertDialog): Unit = baseSendNow(prExt, alert)

            override val alert: AlertDialog = {
              val totalHuman = WalletApp.denom.parsedWithSign(origAmount, cardIn, cardZero)
              val title = new TitleView(getString(dialog_send_ln) format prExt.brDescription)
              val builder = titleBodyAsViewBuilder(title.asColoredView(R.color.cardLightning), manager.content)
              val popup = mkCheckFormNeutral(send, none, neutral, builder, dialog_ok, dialog_cancel, dialog_split)

              def fillFlow(value: CharSequence) = UITask {
                runAnd(title.flow.removeAllViewsInLayout) {
                  addFlowChip(title.flow, getString(dialog_ln_requested).format(totalHuman), R.drawable.border_blue)
                  addFlowChip(title.flow, getString(dialog_ln_expected_fee).format(value), R.drawable.border_blue)
                }
              }

              val sender = new CanBeRepliedTo {
                override def process(reply: Any): Unit = Try {
                  val expectedFees = reply.asInstanceOf[ExpectedFees]
                  val percent = expectedFees.percentOf(origAmount, interHops = 4)
                  fillFlow(getString(dialog_up_to).format(percent) + PERCENT).run
                }
              }

              for (extraEdge <- prExt.extraEdges) LNParams.cm.pf process extraEdge
              LNParams.cm.pf process GetExpectedRouteFees(sender, prExt.pr.nodeId)
              fillFlow(pctCollected.head).run
              popup
            }

            // Prefill with asked amount
            manager.updateText(origAmount)
          }

        case None =>
          new OffChainSender(maxSendable = LNParams.cm.maxSendable(LNParams.cm.all.values), minSendable = LNParams.minPayment) {
            override def isPayEnabled: Boolean = manager.resultMsat >= minSendable && manager.resultMsat <= maxSendable
            override def neutral(alert: AlertDialog): Unit = manager.updateText(maxSendable)
            override def send(alert: AlertDialog): Unit = baseSendNow(prExt, alert)
            override def isNeutralEnabled: Boolean = true

            override val alert: AlertDialog = {
              val title = getString(dialog_send_ln).format(prExt.brDescription).asColoredView(R.color.cardLightning)
              mkCheckFormNeutral(send, none, neutral, titleBodyAsViewBuilder(title, manager.content), dialog_ok, dialog_cancel, dialog_max)
            }

            // Do not prefill since amount is unknown, disable pay button
            updatePopupButton(getPositiveButton(alert), isEnabled = false)
          }
      }

    case lnUrl: LNUrl =>
      lnUrl.fastWithdrawAttempt.toOption match {
        case Some(withdraw) => bringWithdrawPopup(withdraw)
        case None if lnUrl.isAuth => showAuthForm(lnUrl)
        case None => resolveLnurl(lnUrl)
      }

    case _ =>
      whenNone.run
  }

  def resolveLnurl(lnUrl: LNUrl): Unit = {
    val resolve: PartialFunction[LNUrlData, Unit] = {
      case pay: PayRequest => bringPayPopup(pay, lnUrl).run
      case withdraw: WithdrawRequest => UITask(me bringWithdrawPopup withdraw).run
      case nc: NormalChannelRequest => goToWithValue(ClassNames.remotePeerActivityClass, nc)
      case hc: HostedChannelRequest => goToWithValue(ClassNames.remotePeerActivityClass, hc)
      case _ => nothingUsefulTask.run
    }

    snack(contentWindow, getString(dialog_lnurl_processing).format(lnUrl.warnUri).html, dialog_cancel) foreach { snack =>
      def onErrorFromVendor(error: Throwable): Unit = error.getMessage match {
        case msg if msg != null && msg.startsWith("Lightning address is invalid") => onFail(msg)
        case _ => onFail(s"Error from vendor:<br><br><tt>${WalletApp.app.userFacingError(error)}</tt>")
      }
      val level1Sub = lnUrl.level1DataResponse.doOnUnsubscribe(snack.dismiss).doOnTerminate(snack.dismiss)
      val level2Sub = level1Sub.subscribe(resolve, onErrorFromVendor)
      val listener = onButtonTap(level2Sub.unsubscribe)
      snack.setAction(dialog_cancel, listener).show
    }
  }

  def showAuthForm(lnUrl: LNUrl): Unit = lnUrl.k1.foreach { k1 =>
    val (successResource, actionResource) = lnUrl.authAction match {
      case "register" => (lnurl_auth_register_ok, lnurl_auth_register)
      case "auth" => (lnurl_auth_auth_ok, lnurl_auth_auth)
      case "link" => (lnurl_auth_link_ok, lnurl_auth_link)
      case _ => (lnurl_auth_login_ok, lnurl_auth_login)
    }

    val spec = LNUrlAuthSpec(lnUrl.uri.getHost, ByteVector32 fromValidHex k1)
    val title = titleBodyAsViewBuilder(s"<big>${lnUrl.warnUri}</big>".asColoredView(R.color.cardLightning), null)
    mkCheckFormNeutral(doAuth, none, displayInfo, title, actionResource, dialog_cancel, dialog_info)

    def displayInfo(alert: AlertDialog): Unit = {
      val explanation = getString(lnurl_auth_info).format(lnUrl.warnUri, spec.linkingPubKey.humanFour).html
      mkCheckFormNeutral(_.dismiss, none, _ => share(spec.linkingPubKey), new AlertDialog.Builder(me).setMessage(explanation), dialog_ok, -1, dialog_share)
    }

    def doAuth(alert: AlertDialog): Unit = runAnd(alert.dismiss) {
      snack(contentWindow, getString(dialog_lnurl_processing).format(lnUrl.warnUri).html, dialog_cancel) foreach { snack =>
        val uri = lnUrl.uri.buildUpon.appendQueryParameter("sig", spec.derSignatureHex).appendQueryParameter("key", spec.linkingPubKey)
        val level2Obs = LNUrl.level2DataResponse(uri).doOnUnsubscribe(snack.dismiss).doOnTerminate(snack.dismiss)
        val level2Sub = level2Obs.subscribe(_ => UITask(WalletApp.app quickToast successResource).run, onFail)
        val listener = onButtonTap(level2Sub.unsubscribe)
        snack.setAction(dialog_cancel, listener).show
      }
    }
  }

  def isSearchOn: Boolean = walletCards.searchField.getTag.asInstanceOf[Boolean]

  override def onChoiceMade(tag: AnyRef, pos: Int): Unit = (tag, pos) match {
    case (legacy: ElectrumEclairWallet, 0) if legacy.isSigning => transferFromLegacyToModern(legacy)
    case (legacy: ElectrumEclairWallet, 1) if legacy.isSigning => bringBitcoinSpecificScanner(legacy)
    case (CHOICE_RECEIVE_TAG, 0) => goToWithValue(ClassNames.qrChainActivityClass, LNParams.chainWallets.lnWallet)
    case (CHOICE_RECEIVE_TAG, 1) => bringReceivePopup
    case _ =>
  }

  override def PROCEED(state: Bundle): Unit = {
    setContentView(finance.valet.R.layout.activity_hub)
    for (channel <- LNParams.cm.all.values) channel.listeners += me
    LNParams.cm.localPaymentListeners add extraOutgoingListener
    LNParams.fiatRates.listeners += fiatRatesListener
    LNParams.chainWallets.catcher ! chainListener
    LNParams.cm.pf.listeners += me
    instance = me
    doMaxMinView

    bottomActionBar post UITask {
      bottomBlurringArea.setHeightTo(bottomActionBar)
      itemsList.setPadding(0, 0, 0, bottomActionBar.getHeight)
    }

    // TOGGLE MENU

    val defaultButtons = Set("bitcoinPayments", "lightningPayments")
    val checkedButtonTags = WalletApp.getCheckedButtons(defaultButtons)

    for {
      Tuple2(itemId, buttonTag) <- itemsToTags
      if checkedButtonTags.contains(buttonTag)
    } walletCards.toggleGroup.check(itemId)

    walletCards.recoveryPhrase setOnClickListener onButtonTap(me viewRecoveryCode confirmSeedBackup)
    walletCards.fiatUnitPriceAndChange setOnClickListener onButtonTap(LNParams.fiatRates.updateNow)
    walletCards.toggleGroup addOnButtonCheckedListener new OnButtonCheckedListener {
      def onButtonChecked(group: MaterialButtonToggleGroup, checkId: Int, isChecked: Boolean): Unit = {
        WalletApp.putCheckedButtons(itemsToTags.filterKeys(group.getCheckedButtonIds.contains).values.toSet)
        runAnd(updAllInfos)(paymentAdapterDataChanged.run)
      }
    }

    // LIST

    itemsList.addHeaderView(walletCards.view)
    itemsList.setAdapter(paymentsAdapter)
    itemsList.setDividerHeight(0)
    itemsList.setDivider(null)

    // Fill wallet list with wallet card views here
    walletCards.chainCards.init(LNParams.chainWallets.wallets)
    walletCards.updateView

    runInFutureProcessOnUI(loadRecent, none) { _ =>
      // We invite user to the community if: the invite has not been followed before, LN payments were successful, user has been using an app for certain period
      walletCards.communityTeaserAllowed = paymentInfos.forall(_.status == PaymentStatus.SUCCEEDED) && allInfos.size > 4 && allInfos.size < 8
      // User may kill an activity but not an app and on getting back there won't be a chain listener event, so check connectivity once again here
      setVisMany(LNParams.connectionProvider.usesProxy -> walletCards.torIndicator, WalletApp.currentChainNode.isEmpty -> walletCards.offlineIndicator)
      walletCards.updateCommunityTeaser
      walletCards.searchField addTextChangedListener onTextChange(searchWorker.addWork)
      runAnd(updateLnCaches)(paymentAdapterDataChanged.run)
      markAsFailedOnce
    }

    // STREAMS

    val window = 600.millis
    val txEvents = Rx.uniqueFirstAndLastWithinWindow(ChannelMaster.txDbStream, window).doOnNext { _ =>
      reloadTxInfos
      refreshPendingTxStatuses
    }

    val relayEvents = Rx.uniqueFirstAndLastWithinWindow(ChannelMaster.relayDbStream, window).doOnNext(_ => reloadRelayedPreimageInfos)
    val marketEvents = Rx.uniqueFirstAndLastWithinWindow(ChannelMaster.payMarketDbStream, window).doOnNext(_ => reloadPayMarketInfos)
    val paymentEvents = Rx.uniqueFirstAndLastWithinWindow(ChannelMaster.paymentDbStream, window).doOnNext(_ => reloadPaymentInfos)
    val stateEvents = Rx.uniqueFirstAndLastWithinWindow(ChannelMaster.stateUpdateStream, window).doOnNext(_ => updateLnCaches)

    stateSubscription = txEvents.merge(paymentEvents).merge(relayEvents).merge(marketEvents).merge(stateEvents).doOnNext(_ => updAllInfos).subscribe(_ => paymentAdapterDataChanged.run).asSome
    statusSubscription = Rx.uniqueFirstAndLastWithinWindow(ChannelMaster.statusUpdateStream, window).merge(stateEvents).subscribe(_ => UITask(walletCards.updateView).run).asSome
    inFinalizedSubscription = ChannelMaster.inFinalized.collect { case _: IncomingRevealed => true }.subscribe(_ => Vibrator.vibrate).asSome

    timer.scheduleAtFixedRate(paymentAdapterDataChanged, 30000, 30000)
    timer.scheduleAtFixedRate(new TimerTask {
      def run: Unit = Rx.ioQueue.foreach(_ => refreshPendingTxStatuses, none)
    }, 30.minutes.toMillis, 30.minutes.toMillis)
    val backupAllowed = LocalBackup.isAllowed(context = WalletApp.app)
    if (!backupAllowed) {
      val listener = new DialogInterface.OnClickListener {
        override def onClick(dialog: DialogInterface, which: Int): Unit = LocalBackup.askBackupDirectory(me, BACKUP_DIRECTORY_REQUEST_CODE)
      }
      new AlertDialog.Builder(me).setTitle(settings_backup_disabled).setMessage(settings_backup_info)
        .setPositiveButton(settings_choose_directory, listener).setNegativeButton(dialog_cancel, null).show
    }
  }

  // VIEW HANDLERS

  def bringSearch(view: View): Unit = {
    walletCards.searchField.setTag(true)
    TransitionManager.beginDelayedTransition(contentWindow)
    setVisMany(false -> walletCards.defaultHeader, false -> walletCards.listCaption, true -> walletCards.searchField)
    showKeys(walletCards.searchField)
  }

  def rmSearch(view: View): Unit = {
    walletCards.searchField.setTag(false)
    walletCards.searchField.setText(new String)
    TransitionManager.beginDelayedTransition(contentWindow)
    setVisMany(WalletApp.maximizedView -> walletCards.defaultHeader, true -> walletCards.listCaption, false -> walletCards.searchField)
    WalletApp.app.hideKeys(walletCards.searchField)
  }

  def maxMinView(view: View): Unit = {
    TransitionManager.beginDelayedTransition(contentWindow)
    WalletApp.app.prefs.edit.putBoolean(WalletApp.MAXIMIZED_VIEW, !WalletApp.maximizedView).commit
    doMaxMinView
  }

  def doMaxMinView: Unit = {
    setVis(isVisible = WalletApp.maximizedView, walletCards.defaultHeader)
    setVis(isVisible = !WalletApp.maximizedView, walletCards.minimizeView)
    setVis(isVisible = WalletApp.maximizedView, walletCards.maximizeView)
  }

  def bringSendOptions(view: View): Unit = {
    def doBringSendInputWithOptionalScan: Unit = {
      val (container, extraInputLayout, extraInput) = singleInputPopup
      val builder = titleBodyAsViewBuilder(title = null, body = container)
      def switchToScanner(alert: AlertDialog): Unit = runAnd(alert.dismiss)(me bringScanner null)
      mkCheckFormNeutral(proceed, none, switchToScanner, builder, dialog_ok, dialog_cancel, dialog_scan)
      extraInputLayout.setHint(typing_hints)
      showKeys(extraInput)

      def proceed(alert: AlertDialog): Unit = runAnd(alert.dismiss) {
        runInFutureProcessOnUI(InputParser recordValue extraInput.getText.toString, onFail) { _ =>
          def attemptProcessInput: Unit = runAnd(doBringSendInputWithOptionalScan)(nothingUsefulTask.run)
          me checkExternalData UITask(attemptProcessInput)
        }
      }
    }

    doBringSendInputWithOptionalScan
  }

  def bringScanner(view: View): Unit = {
    val onScan = UITask(me checkExternalData nothingUsefulTask)
    val sheet = new sheets.OnceBottomSheet(me, getString(typing_hints).asSome, onScan)
    callScanner(sheet)
  }

  def bringBitcoinSpecificScanner(fromWallet: ElectrumEclairWallet): Unit = {
    def resolveLegacyWalletBtcAddressQr: Unit = InputParser.checkAndMaybeErase {
      case uri: BitcoinUri if Try(LNParams addressToPubKeyScript uri.address).isSuccess =>
        bringSendBitcoinPopup(uri, fromWallet)
      case _ => nothingUsefulTask.run
    }

    val instruction = getString(scan_btc_address).asSome
    def onData: Runnable = UITask(resolveLegacyWalletBtcAddressQr)
    val sheet = new sheets.OnceBottomSheet(me, instruction, onData)
    callScanner(sheet)
  }

  def bringReceiveOptions(view: View): Unit = {
    val options = Array(dialog_receive_btc, dialog_receive_ln).map(getString).map(_.html)
    val list = me selectorList new ArrayAdapter(me, android.R.layout.simple_expandable_list_item_1, options)
    new sheets.ChoiceBottomSheet(list, CHOICE_RECEIVE_TAG, me).show(getSupportFragmentManager, "unused-tag")
  }

  def bringLegacyWalletMenuSpendOptions(wallet: ElectrumEclairWallet): Unit = {
    val options = Array(dialog_legacy_transfer_btc, dialog_legacy_send_btc).map(getString)
    val list = me selectorList new ArrayAdapter(me, android.R.layout.simple_expandable_list_item_1, options)
    new sheets.ChoiceBottomSheet(list, wallet, me).show(getSupportFragmentManager, "unused-legacy-tag")
  }

  def goToStatPage(view: View): Unit = goTo(ClassNames.chanActivityClass)

  def goToSettingsPage(view: View): Unit = goTo(ClassNames.settingsActivityClass)

  def transferFromLegacyToModern(legacy: ElectrumEclairWallet): Unit = {
    runFutureProcessOnUI(LNParams.chainWallets.lnWallet.getReceiveAddresses, onFail) { addresses =>
      val labelAndMessage = s"?label=${me getString btc_transfer_label}&message=${me getString btc_transfer_message}"
      val uri = BitcoinUri.fromRaw(InputParser.bitcoin + addresses.firstAccountAddress + labelAndMessage)
      bringSendBitcoinPopup(uri, legacy)
    }
  }

  private def makeCandidateIdentity(fromWallet: ElectrumEclairWallet, mode: String): BroadcastCandidateIdentity =
    BroadcastCandidateIdentity(fromWallet.ewt.xPub.publicKey.toString, LNParams.chainHash.toString, mode)

  private def satPerVByteText(rate: FeeratePerKw): String =
    SatDenomination.fromMsat(FeeratePerByte(rate).feerate).bigDecimal.stripTrailingZeros.toPlainString

  private def makeConfirmPolicyMeta(rate: FeeratePerKw,
                                    tx: Transaction,
                                    totalFeeSat: Long): ConfirmPolicyMeta = {
    val vsize = (tx.weight(Protocol.PROTOCOL_VERSION) + 3) / 4
    ConfirmPolicyMeta(
      selectedRateSatVb = satPerVByteText(rate),
      candidateVSize = vsize,
      totalFeeSat = totalFeeSat
    )
  }

  // Destination outputs as they are in the generated tx, not as they were requested: a response echoes the requested map.
  // Change outputs are left out unless a requested destination uses the same script. Repeated scripts are summed, so they never match one requested row.
  private def previewDestinationOutputs(response: GenerateTxResponse, requestedScripts: Set[ByteVector]): Map[ByteVector, Satoshi] =
    response.tx.txOut
      .filter(out => requestedScripts.contains(out.publicKeyScript) || !response.data.publicScriptChangeMap.contains(out.publicKeyScript))
      .groupBy(_.publicKeyScript)
      .map { case script ~ outs => script -> outs.map(_.amount).sum }

  private def snapshotFor(identity: BroadcastCandidateIdentity,
                          tx: Transaction,
                          totalFeeSat: Long,
                          totalAmountSat: Long,
                          updatedAtMs: Long): BroadcastCandidateSnapshot =
    HubActivity.productionSnapshotFor(identity, tx, totalFeeSat, totalAmountSat, updatedAtMs)

  private def showPendingUnknownGate(identity: BroadcastCandidateIdentity,
                                     pending: PendingUnknownBroadcast): Unit = {
    def showClearAcknowledgement: Unit = {
      val warning = getString(dialog_send_btc_pending_unknown_clear_notice)
      val confirmBuilder = new AlertDialog.Builder(me).setMessage(warning)
      mkCheckForm(
        ok = alert => runAnd(alert.dismiss) {
          val cleared = recoveryCoordinator.clearPendingUnknown(identity)
          if (!cleared) onFail(getString(dialog_send_btc_store_warning).format("clear failed"))
        },
        no = none,
        bld = confirmBuilder,
        okRes = dialog_ok,
        noRes = dialog_cancel
      )
    }

    val detail = getString(dialog_send_btc_pending_unknown_detail).format(pending.txid)
    val message = s"${getString(dialog_send_btc_pending_unknown)}\n\n$detail"
    val builder = new AlertDialog.Builder(me).setMessage(message)

    mkCheckFormNeutral(
      ok = _.dismiss,
      no = none,
      neutral = alert => runAnd(alert.dismiss) {
        showClearAcknowledgement
      },
      bld = builder,
      okRes = dialog_ok,
      noRes = dialog_cancel,
      neutralRes = dialog_send_btc_pending_unknown_clear
    )
  }

  private def showPlainBackendMessage(message: String): Unit = {
    val builder = new AlertDialog.Builder(me).setMessage(message)
    mkCheckForm(ok = _.dismiss, no = none, bld = builder, okRes = dialog_ok, noRes = dialog_cancel)
  }

  // An earlier payment may still be confirmed, and it does not spend the same coins, so a recipient could be paid twice
  private def warnIfPaidAlready(scripts: Set[ByteVector])(proceed: => Unit): Unit =
    HubActivity.unseenPaymentsTo(scripts, LNParams.chainWallets.wallets.flatMap(_.info.sentTxs)) match {
      case Nil => proceed
      case unseen =>
        val message = getString(dialog_send_btc_paid_unseen).format(unseen.map(_.tx.txid.toHex) mkString "\n")
        val builder = new AlertDialog.Builder(me).setMessage(message)
        mkCheckForm(warning => runAnd(warning.dismiss)(proceed), none, builder, dialog_send_btc_pay_again, dialog_cancel)
    }

  private def renderBroadcastDecision(decision: OnChainSendRecoveryCoordinator.BroadcastDecision,
                                      sendView: ChainSendView,
                                      alert: AlertDialog): Boolean = {
    decision match {
      case OnChainSendRecoveryCoordinator.BroadcastAccepted => true

      case acceptedWithWarning: OnChainSendRecoveryCoordinator.BroadcastAcceptedWithWarning =>
        onFail(getString(dialog_send_btc_store_warning).format(acceptedWithWarning.reason))
        true

      case rejected: OnChainSendRecoveryCoordinator.BroadcastRejected =>
        val requiredLine =
          if (rejected.isMinRelayFee && rejected.requiredFeeUnit.contains("sat-total")) {
            rejected.requiredTotalFeeSat.map { feeSat =>
              "\n\n" + getString(dialog_send_btc_min_relay_required_total).format(feeSat.toString)
            }.getOrElse(new String)
          } else new String

        val message = rejected.rawReason + requiredLine
        val action = HubActivity.reviewFeeActionFor(rejected)
        if (action.openDraftEdit) {
          val builder = new AlertDialog.Builder(me).setMessage(message)
          mkCheckFormNeutral(
            ok = _.dismiss,
            no = none,
            neutral = review => runAnd(review.dismiss) {
              sendView.switchToEdit(alert)
            },
            bld = builder,
            okRes = dialog_ok,
            noRes = dialog_cancel,
            neutralRes = dialog_send_btc_review_fee
          )
        } else showPlainBackendMessage(message)

        false

      case unknown: OnChainSendRecoveryCoordinator.BroadcastUnknown =>
        val detail = getString(dialog_send_btc_pending_unknown_detail).format(unknown.txid)
        showPlainBackendMessage(s"${getString(dialog_send_btc_pending_unknown)}\n\n$detail")
        false

      case OnChainSendRecoveryCoordinator.BroadcastNotSent =>
        showPlainBackendMessage(getString(error_btc_broadcast_fail))
        false

      case storeFailure: OnChainSendRecoveryCoordinator.BroadcastStoreFailure =>
        showPlainBackendMessage(getString(dialog_send_btc_store_warning).format(storeFailure.reason))
        false
    }
  }

  def bringSendBitcoinPopup(uri: BitcoinUri, fromWallet: ElectrumEclairWallet): Unit = {
    val sendView = new ChainSendView(fromWallet, getString(dialog_set_label).asSome, dialog_visibility_private)
    val chainPubKeyScript = LNParams.addressToPubKeyScript(uri.address)
    var reviewGeneration = 0L
    var approvedFinalSend: Option[(Long, String)] = None

    def invalidateHardwareReviewSession(): Unit = {
      reviewGeneration = reviewGeneration + 1L
      approvedFinalSend = None
      sendView.chainReaderView.onSignedTx = _ => ()
    }

    def bindFinalSendListener(finalSendButton: View, tx: Transaction): Unit = {
      val callbackGeneration = reviewGeneration
      val fingerprint = UnsignedIntentFingerprint.of(tx)
      approvedFinalSend = Some(callbackGeneration -> fingerprint)
      finalSendButton.setEnabled(true)
      finalSendButton setOnClickListener onButtonTap {
        if (HubActivity.isApprovedFinalSend(callbackGeneration, reviewGeneration, approvedFinalSend, tx)) {
          finalSendButton.setEnabled(false)
          process(tx)
        }
      }
    }

    sendView.onReviewInvalidated = () => invalidateHardwareReviewSession()

    def attempt(alert: AlertDialog): Unit = warnIfPaidAlready(Set(chainPubKeyScript)) {
      val identity = makeCandidateIdentity(fromWallet, mode = "single-send")
      recoveryCoordinator.gateNewAttempt(identity) match {
        case blocked: OnChainSendRecoveryCoordinator.GateBlockedByPendingUnknown =>
          showPendingUnknownGate(identity, blocked.pending)

        case storeFailure: OnChainSendRecoveryCoordinator.GateBlockedByStoreFailure =>
          showPlainBackendMessage(getString(dialog_send_btc_store_warning).format(storeFailure.reason))

        case OnChainSendRecoveryCoordinator.GateAllowed =>
          val selectedRate = feeView.rate
          reviewGeneration = reviewGeneration + 1L
          val thisGeneration = reviewGeneration

          runFutureProcessOnUI(fromWallet.makeTx(chainPubKeyScript, sendView.manager.resultMsat.truncateToSatoshi, Map.empty, selectedRate), onFail) { response =>
            LiveApprovalController.runIfCurrentGeneration(
              callbackGeneration = thisGeneration,
              currentGeneration = reviewGeneration,
              onStale = () => (),
              onLive = () => {
                // It is fine to use the first map element here: we send to single address so response may will always have a single element (change not included)
                val finalSendButton = sendView.chainConfirmView.chainButtonsView.chainNextButton
                val totalSendAmount = response.pubKeyScriptToAmount.values.head.toMilliSatoshi
                val policyMeta = makeConfirmPolicyMeta(selectedRate, response.tx, response.fee.toLong)
                val previewSnapshot = snapshotFor(identity, response.tx, response.fee.toLong, totalSendAmount.truncateToSatoshi.toLong, System.currentTimeMillis)

                val verifiedSingleDestination = BaseActivity.AddressPresentation
                  .verifiedSingleConfirmDestination(uri.address, LNParams.addressToPubKeyScript, previewDestinationOutputs(response, Set(chainPubKeyScript)))

                verifiedSingleDestination match {
                  case Left(error) =>
                    alert.dismiss
                    onFail(error)
                  case Right(destination) =>
                    val confirmDestinations = Seq(destination)

                    if (fromWallet.isSigning) {
                      bindFinalSendListener(finalSendButton, response.tx)
                      sendView.switchToConfirm(alert, totalSendAmount, response.fee.toMilliSatoshi, confirmDestinations, policyMeta.asSome)
                    } else if (fromWallet.hasFingerprint) {
                      sendView.chainReaderView.onSignedTx = signedTx => UITask {
                        LiveApprovalController.runIfCurrentGeneration(
                          callbackGeneration = thisGeneration,
                          currentGeneration = reviewGeneration,
                          onStale = () => (),
                          onLive = () => {
                            if (signedTx.txOut.toSet != response.tx.txOut.toSet) alert.dismiss
                            val signedSnapshot = snapshotFor(identity, signedTx, response.fee.toLong, totalSendAmount.truncateToSatoshi.toLong, System.currentTimeMillis)
                            val action = LiveApprovalController.actionFor(recoveryCoordinator, Some(previewSnapshot), signedSnapshot)
                            LiveApprovalController.apply(
                              action = action,
                              onApprove = () => {
                                bindFinalSendListener(finalSendButton, signedTx)
                                val signedPolicyMeta = makeConfirmPolicyMeta(selectedRate, signedTx, response.fee.toLong)
                                sendView.switchToConfirm(alert, totalSendAmount, response.fee.toMilliSatoshi, confirmDestinations, signedPolicyMeta.asSome)
                              },
                              onEdit = () => {
                                sendView.switchToEdit(alert)
                                onFail(getString(dialog_send_btc_review_changed))
                              },
                              onResign = () => {
                                sendView.switchToEdit(alert)
                                onFail(getString(dialog_send_btc_resign_required))
                              }
                            )
                          }
                        )
                      }.run

                      val masterFingerprint = fromWallet.info.core.masterFingerprint.get
                      val psbt = prepareBip84Psbt(response, masterFingerprint)
                      sendView.switchToHardwareOutgoing(alert, psbt)
                    } else alert.dismiss
                }
              }
            )
          }
      }
    }

    lazy val alert = {
      def switchToLn(alert: AlertDialog): Unit = {
        uri.prExt.foreach(ext => InputParser.value = ext)
        checkExternalData(noneRunnable)
        alert.dismiss
      }

      def useMax(alert: AlertDialog): Unit = {
        val max = fromWallet.info.lastBalance.toMilliSatoshi
        sendView.manager.updateText(value = max)
      }

      val editTitle = sendEditTitleViewFromUri(uri, fromWallet.info.label)
      val confirmTitle = confirmTitleViewFromUri(uri)
      addFlowChip(confirmTitle.flow, getString(dialog_send_btc_from).format(fromWallet.info.label), R.drawable.border_yellow)

      val editTitleView = editTitle.asColoredView(me chainWalletBackground fromWallet)
      val confirmTitleView = confirmTitle.asColoredView(me chainWalletBackground fromWallet)
      val titleContainer = new LinearLayout(me)
      titleContainer.setOrientation(LinearLayout.VERTICAL)
      titleContainer.addView(editTitleView)
      titleContainer.addView(confirmTitleView)

      def syncTitle(section: HasHostView): Unit = {
        val useEditTitle = section == sendView.chainEditView
        setVis(isVisible = useEditTitle, editTitleView)
        setVis(isVisible = !useEditTitle, confirmTitleView)
      }

      sendView.onSectionSwitched = section => syncTitle(section)
      syncTitle(sendView.chainEditView)

      val neutralRes = if (uri.amount.isDefined) -1 else dialog_max
      val builder = titleBodyAsViewBuilder(titleContainer, sendView.body)
      if (uri.prExt.isEmpty) mkCheckFormNeutral(attempt, none, useMax, builder, dialog_ok, dialog_cancel, neutralRes)
      else mkCheckFormNeutral(attempt, none, switchToLn, builder, dialog_ok, dialog_cancel, lightning_wallet)
    }

    lazy val process: Transaction => Unit = signedTx => {
      val transactionLabel = sendView.manager.resultExtraInput orElse uri.label orElse uri.message
      WalletApp.txDescriptions(signedTx.txid) = PlainTxDescription(uri.address :: Nil, transactionLabel)
      AsyncBroadcastDispatcher.start(
        sendFuture = notifyAndBroadcastDetailed(fromWallet, signedTx),
        toDecision = result => recoveryCoordinator.handleBroadcastResult(signedTx.txid.toString, result),
        // The outcome is shown even if the user tapped Edit or Cancel while the broadcast ran:
        // an accepted payment must close the dialog so the same draft cannot be sent again
        onDecision = decision => UITask {
          val accepted = renderBroadcastDecision(decision, sendView, alert)
          if (accepted && AsyncBroadcastDispatcher.isAccepted(decision)) alert.dismiss
        }.run
      )
    }

    lazy val feeView = new FeeView[GenerateTxResponse](FeeratePerByte(FeeratePerKw.MinimumFeeratePerKw), sendView.chainEditView.host) {
      rate = LNParams.feeRates.info.onChainFeeConf.feeEstimator.getFeeratePerKw(LNParams.feeRates.info.onChainFeeConf.feeTargets.mutualCloseBlockTarget)

      worker = new ThrottledWork[String, GenerateTxResponse] {
        // This is a generic sending facility which may send to non-segwit, so always use a safer high dust threshold
        override def error(exception: Throwable): Unit = update(feeOpt = None, showIssue = sendView.manager.resultMsat >= LNParams.chainWallets.params.dustLimit)
        def work(reason: String): Observable[GenerateTxResponse] = Rx fromFutureOnIo fromWallet.makeTx(chainPubKeyScript, sendView.manager.resultMsat.truncateToSatoshi, Map.empty, rate)
        def process(reason: String, response: GenerateTxResponse): Unit = update(feeOpt = response.fee.toMilliSatoshi.asSome, showIssue = false)
      }

      override def update(feeOpt: Option[MilliSatoshi], showIssue: Boolean): Unit = UITask {
        updatePopupButton(getPositiveButton(alert), feeOpt.isDefined)
        super.update(feeOpt, showIssue)
      }.run
    }

    // Automatically update a candidate transaction each time user changes amount value
    sendView.manager.inputAmount addTextChangedListener onTextChange(feeView.worker.addWork)
    alert.setOnDismissListener(new DialogInterface.OnDismissListener {
      override def onDismiss(dialog: DialogInterface): Unit = {
        invalidateHardwareReviewSession()
        sendView.onDismissListener.onDismiss(dialog)
      }
    })
    feeView.update(feeOpt = None, showIssue = false)

    uri.amount foreach { asked =>
      sendView.manager.updateText(value = asked)
      sendView.manager.inputAmount.setEnabled(false)
      sendView.manager.fiatInputAmount.setEnabled(false)
    }
  }

  def bringSendMultiBitcoinPopup(addressToAmount: MultiAddressParser.AddressToAmount, fromWallet: ElectrumEclairWallet): Unit = {
    val rawDestinations = addressToAmount.values.toList
    val hasAmbiguousDuplicates = rawDestinations.groupBy { case address ~ _ => LNParams.addressToPubKeyScript(address) }.exists {
      case _ ~ rows => rows.size > 1
    }
    if (hasAmbiguousDuplicates) {
      onFail("Could not verify destination outputs in batch transaction preview")
      return
    }

    val scriptToAmount = rawDestinations.map { case address ~ amount => LNParams.addressToPubKeyScript(address) -> amount }.toMap
    val sendView: ChainSendView = new ChainSendView(fromWallet, badge = None, visibilityRes = -1)
    var reviewGeneration = 0L
    var approvedFinalSend: Option[(Long, String)] = None

    def invalidateHardwareReviewSession(): Unit = {
      reviewGeneration = reviewGeneration + 1L
      approvedFinalSend = None
      sendView.chainReaderView.onSignedTx = _ => ()
    }

    def bindFinalSendListener(finalSendButton: View, tx: Transaction): Unit = {
      val callbackGeneration = reviewGeneration
      val fingerprint = UnsignedIntentFingerprint.of(tx)
      approvedFinalSend = Some(callbackGeneration -> fingerprint)
      finalSendButton.setEnabled(true)
      finalSendButton setOnClickListener onButtonTap {
        if (HubActivity.isApprovedFinalSend(callbackGeneration, reviewGeneration, approvedFinalSend, tx)) {
          finalSendButton.setEnabled(false)
          process(tx)
        }
      }
    }

    sendView.onReviewInvalidated = () => invalidateHardwareReviewSession()

    def attempt(alert: AlertDialog): Unit = warnIfPaidAlready(scriptToAmount.keySet) {
      val identity = makeCandidateIdentity(fromWallet, mode = "batch-send")
      recoveryCoordinator.gateNewAttempt(identity) match {
        case blocked: OnChainSendRecoveryCoordinator.GateBlockedByPendingUnknown =>
          showPendingUnknownGate(identity, blocked.pending)

        case storeFailure: OnChainSendRecoveryCoordinator.GateBlockedByStoreFailure =>
          showPlainBackendMessage(getString(dialog_send_btc_store_warning).format(storeFailure.reason))

        case OnChainSendRecoveryCoordinator.GateAllowed =>
          val selectedRate = feeView.rate
          reviewGeneration = reviewGeneration + 1L
          val thisGeneration = reviewGeneration

          runFutureProcessOnUI(fromWallet.makeBatchTx(scriptToAmount, selectedRate), onFail) { response =>
            LiveApprovalController.runIfCurrentGeneration(
              callbackGeneration = thisGeneration,
              currentGeneration = reviewGeneration,
              onStale = () => (),
              onLive = () => {
                // It is fine to sum the whole map element here: possible change output will never be present in it
                val finalSendButton = sendView.chainConfirmView.chainButtonsView.chainNextButton
                val totalSendAmount = response.pubKeyScriptToAmount.values.sum.toMilliSatoshi
                val policyMeta = makeConfirmPolicyMeta(selectedRate, response.tx, response.fee.toLong)
                val verifiedDestinations = BaseActivity.AddressPresentation
                  .verifiedBatchConfirmDestinations(rawDestinations, LNParams.addressToPubKeyScript, previewDestinationOutputs(response, scriptToAmount.keySet))

                verifiedDestinations match {
                  case Left(error) =>
                    alert.dismiss
                    onFail(error)
                  case Right(destinations) =>
                    val confirmDestinations = destinations

                    if (fromWallet.isSigning) {
                      bindFinalSendListener(finalSendButton, response.tx)
                      sendView.switchToConfirm(alert, totalSendAmount, response.fee.toMilliSatoshi, confirmDestinations, policyMeta.asSome)
                    } else if (fromWallet.hasFingerprint) {
                      val previewSnapshot = snapshotFor(identity, response.tx, response.fee.toLong, totalSendAmount.truncateToSatoshi.toLong, System.currentTimeMillis)
                      sendView.chainReaderView.onSignedTx = signedTx => UITask {
                        LiveApprovalController.runIfCurrentGeneration(
                          callbackGeneration = thisGeneration,
                          currentGeneration = reviewGeneration,
                          onStale = () => (),
                          onLive = () => {
                            if (signedTx.txOut.toSet != response.tx.txOut.toSet) alert.dismiss
                            val signedSnapshot = snapshotFor(identity, signedTx, response.fee.toLong, totalSendAmount.truncateToSatoshi.toLong, System.currentTimeMillis)
                            val action = LiveApprovalController.actionFor(recoveryCoordinator, Some(previewSnapshot), signedSnapshot)
                            LiveApprovalController.apply(
                              action = action,
                              onApprove = () => {
                                bindFinalSendListener(finalSendButton, signedTx)
                                val signedPolicyMeta = makeConfirmPolicyMeta(selectedRate, signedTx, response.fee.toLong)
                                sendView.switchToConfirm(alert, totalSendAmount, response.fee.toMilliSatoshi, confirmDestinations, signedPolicyMeta.asSome)
                              },
                              onEdit = () => {
                                sendView.switchToEdit(alert)
                                onFail(getString(dialog_send_btc_review_changed))
                              },
                              onResign = () => {
                                sendView.switchToEdit(alert)
                                onFail(getString(dialog_send_btc_resign_required))
                              }
                            )
                          }
                        )
                      }.run

                      val masterFingerprint = fromWallet.info.core.masterFingerprint.get
                      val psbt = prepareBip84Psbt(response, masterFingerprint)
                      sendView.switchToHardwareOutgoing(alert, psbt)
                    } else alert.dismiss
                }
              }
            )
          }
      }
    }

    lazy val alert = {
      val editTitle = sendEditTitleViewForBatch(fromWallet.info.label)
      val confirmTitle = new TitleView(me getString dialog_confirm_transaction)
      addFlowChip(confirmTitle.flow, getString(dialog_send_btc_from).format(fromWallet.info.label), R.drawable.border_yellow)

      val editTitleView = editTitle.asColoredView(me chainWalletBackground fromWallet)
      val confirmTitleView = confirmTitle.asColoredView(me chainWalletBackground fromWallet)
      val titleContainer = new LinearLayout(me)
      titleContainer.setOrientation(LinearLayout.VERTICAL)
      titleContainer.addView(editTitleView)
      titleContainer.addView(confirmTitleView)

      def syncTitle(section: HasHostView): Unit = {
        val useEditTitle = section == sendView.chainEditView
        setVis(isVisible = useEditTitle, editTitleView)
        setVis(isVisible = !useEditTitle, confirmTitleView)
      }

      sendView.onSectionSwitched = section => syncTitle(section)
      syncTitle(sendView.chainEditView)

      val builder = titleBodyAsViewBuilder(titleContainer, sendView.body)
      mkCheckForm(attempt, none, builder, dialog_ok, dialog_cancel)
    }

    lazy val process: Transaction => Unit = signedTx => {
      WalletApp.txDescriptions(signedTx.txid) = PlainTxDescription(addressToAmount.values.firstItems.toList)
      AsyncBroadcastDispatcher.start(
        sendFuture = notifyAndBroadcastDetailed(fromWallet, signedTx),
        toDecision = result => recoveryCoordinator.handleBroadcastResult(signedTx.txid.toString, result),
        // The outcome is shown even if the user tapped Edit or Cancel while the broadcast ran:
        // an accepted payment must close the dialog so the same draft cannot be sent again
        onDecision = decision => UITask {
          val accepted = renderBroadcastDecision(decision, sendView, alert)
          if (accepted && AsyncBroadcastDispatcher.isAccepted(decision)) alert.dismiss
        }.run
      )
    }

    lazy val feeView = new FeeView[GenerateTxResponse](FeeratePerByte(FeeratePerKw.MinimumFeeratePerKw), sendView.chainEditView.host) {
      rate = LNParams.feeRates.info.onChainFeeConf.feeEstimator.getFeeratePerKw(LNParams.feeRates.info.onChainFeeConf.feeTargets.mutualCloseBlockTarget)

      worker = new ThrottledWork[String, GenerateTxResponse] {
        def process(reason: String, response: GenerateTxResponse): Unit = update(feeOpt = response.fee.toMilliSatoshi.asSome, showIssue = false)
        def work(reason: String): Observable[GenerateTxResponse] = Rx fromFutureOnIo fromWallet.makeBatchTx(scriptToAmount, rate)
        override def error(exception: Throwable): Unit = update(feeOpt = None, showIssue = true)
      }

      override def update(feeOpt: Option[MilliSatoshi], showIssue: Boolean): Unit = UITask {
        updatePopupButton(getPositiveButton(alert), feeOpt.isDefined)
        super.update(feeOpt, showIssue)
      }.run
    }

    for (address ~ amount <- addressToAmount.values.reverse) {
      val humanAmount = WalletApp.denom.parsedWithSign(amount.toMilliSatoshi, cardIn, cardZero)
      val parent = getLayoutInflater.inflate(R.layout.frag_two_sided_item, null)
      new TwoSidedItem(parent, address.short.html, humanAmount.html)
      sendView.chainEditView.host.addView(parent, 0)
    }

    // Hide address facility, we display a list of addresses instead
    setVis(isVisible = false, sendView.chainEditView.inputChain)
    alert.setOnDismissListener(new DialogInterface.OnDismissListener {
      override def onDismiss(dialog: DialogInterface): Unit = {
        invalidateHardwareReviewSession()
        sendView.onDismissListener.onDismiss(dialog)
      }
    })
    feeView.update(feeOpt = None, showIssue = false)
    feeView.worker addWork "MULTI-SEND-INIT-CALL"
  }

  def bringReceivePopup: Unit = lnReceiveGuard(LNParams.cm.all.values, contentWindow) {
    val holdPeriodInMinutes: String = getString(popup_hold).format(LNParams.maxHoldSecs / 60)
    new OffChainReceiver(LNParams.cm.all.values, initMaxReceivable = Long.MaxValue.msat, initMinReceivable = 0L.msat, privateNodeId = true) {
      override def getManager: RateManager = new RateManager(body, getString(dialog_add_description).asSome, dialog_visibility_sender, LNParams.fiatRates.info.rates, WalletApp.fiatCode)
      override def processInvoice(payRequestExt: PaymentRequestExt): Unit = goToWithValue(ClassNames.qrInvoiceActivityClass, payRequestExt)
      override def getTitleText: String = getString(dialog_receive_ln)

      override def getDescription: PaymentDescription = {
        val invoiceText = manager.resultExtraInput.getOrElse(new String)
        val hold = if (manager.holdPayment.isChecked) Some(LNParams.maxHoldSecs) else None
        PaymentDescription(split = None, label = None, semanticOrder = None, invoiceText, holdPeriodSec = hold)
      }

      manager.holdPayment.setText(holdPeriodInMinutes.html)
      setVis(isVisible = true, manager.holdPayment)
    }
  }

  def bringWithdrawPopup(data: WithdrawRequest): Unit = lnReceiveGuard(LNParams.cm.all.values, contentWindow) {
    new OffChainReceiver(LNParams.cm.all.values, initMaxReceivable = data.maxWithdrawable.msat, initMinReceivable = data.minCanReceive, privateNodeId = true) {
      override def getManager: RateManager = new RateManager(body, getString(dialog_set_label).asSome, dialog_visibility_private, LNParams.fiatRates.info.rates, WalletApp.fiatCode)
      override def getDescription: PaymentDescription = PaymentDescription(split = None, label = manager.resultExtraInput, semanticOrder = None, invoiceText = new String, meta = data.descriptionOpt)
      override def getTitleText: String = getString(dialog_lnurl_withdraw).format(data.callbackUri.getHost, data.descriptionOpt.map(desc => s"<br><br>$desc") getOrElse new String)
      override def processInvoice(prExt: PaymentRequestExt): Unit = data.requestWithdraw(prExt).foreach(none, onFail)
    }
  }

  def bringPayPopup(data: PayRequest, lnUrl: LNUrl): TimerTask = UITask {
    new OffChainSender(maxSendable = LNParams.cm.maxSendable(LNParams.cm.all.values) min data.maxSendable.msat, minSendable = data.minSendable.msat max LNParams.minPayment) {
      override lazy val manager: RateManager = new RateManager(body, data.commentAllowed.map(_ => me getString dialog_add_comment), dialog_visibility_receiver, LNParams.fiatRates.info.rates, WalletApp.fiatCode)
      val expectedIds: ExpectedIds = ExpectedIds(wantsAuth = None, wantsRandomKey = false)
      val maxCommentLength: Int = data.commentAllowed.getOrElse(0)
      val randKey: Crypto.PrivateKey = randomKey

      override def isNeutralEnabled: Boolean = manager.resultMsat >= LNParams.minPayment && manager.resultMsat <= minSendable - LNParams.minPayment
      override def isPayEnabled: Boolean = manager.resultMsat >= minSendable && manager.resultMsat <= maxSendable
      private def getComment: String = manager.resultExtraInput.getOrElse(new String).take(maxCommentLength)

      override def neutral(alert: AlertDialog): Unit = runAnd(alert.dismiss) {
        snack(contentWindow, getString(dialog_lnurl_splitting).format(data.callbackUri.getHost).html, dialog_cancel) foreach { snack =>
          val level2Obs = getFinal(amount = minSendable).doOnUnsubscribe(snack.dismiss).doOnTerminate(snack.dismiss)
          val level2Sub = level2Obs.subscribe(payReqFinal => proceed(payReqFinal).run, onFail)
          val listener = onButtonTap(level2Sub.unsubscribe)
          snack.setAction(dialog_cancel, listener).show
        }

        def proceed(pf: PayRequestFinal): TimerTask = UITask {
          lnSendGuard(pf.prExt, container = contentWindow) { _ =>
            val paymentOrder = SemanticOrder(id = lnUrl.request, order = -System.currentTimeMillis)
            val cmd = LNParams.cm.makeSendCmd(pf.prExt, LNParams.cm.all.values.toList, LNParams.cm.feeReserve(manager.resultMsat), manager.resultMsat).modify(_.split.totalSum).setTo(minSendable)
            val pd = PaymentDescription(cmd.split.asSome, label = None, semanticOrder = paymentOrder.asSome, invoiceText = new String, data.meta.textPlain.asSome)
            goToWithValue(value = SplitParams(pf.prExt, pf.successAction, pd, cmd, typicalChainTxFee), target = ClassNames.qrSplitActivityClass)
          }
        }
      }

      override def send(alert: AlertDialog): Unit = runAnd(alert.dismiss) {
        val amountHuman = WalletApp.denom.parsedWithSign(manager.resultMsat, cardIn, cardZero).html
        snack(contentWindow, getString(dialog_lnurl_sending).format(amountHuman, data.callbackUri.getHost).html, dialog_cancel) foreach { snack =>
          val level2Obs = getFinal(manager.resultMsat).doOnUnsubscribe(snack.dismiss).doOnTerminate(snack.dismiss)
          val level2Sub = level2Obs.subscribe(payReqFinal => proceed(payReqFinal).run, onFail)
          val listener = onButtonTap(level2Sub.unsubscribe)
          snack.setAction(dialog_cancel, listener).show
        }

        def proceed(pf: PayRequestFinal): TimerTask = UITask {
          lnSendGuard(pf.prExt, container = contentWindow) { _ =>
            val linkOrder = SemanticOrder(id = lnUrl.request, order = Long.MinValue)
            val paymentOrder = SemanticOrder(id = lnUrl.request, order = -System.currentTimeMillis)
            val cmd = LNParams.cm.makeSendCmd(pf.prExt, LNParams.cm.all.values.toList, LNParams.cm.feeReserve(manager.resultMsat), manager.resultMsat).modify(_.split.totalSum).setTo(manager.resultMsat)
            val pd = PaymentDescription(split = None, label = None, semanticOrder = paymentOrder.asSome, invoiceText = new String, meta = data.meta.textPlain.asSome)
            replaceOutgoingPayment(pf.prExt, pd, pf.successAction, sentAmount = cmd.split.myPart)
            LNParams.cm.localSend(cmd)

            if (!pf.isThrowAway) {
              val currentLabel = lnUrlPayLinks.find(_.payString == lnUrl.request).flatMap(_.description.label)
              val desc = LNUrlDescription(currentLabel, linkOrder.asSome, randKey.value.toHex, pf.prExt.pr.paymentHash, pf.prExt.pr.paymentSecret.get, manager.resultMsat)
              val info = LNUrlPayLink(domain = lnUrl.uri.getHost, payString = lnUrl.request, data.metadata, updatedAt = System.currentTimeMillis, desc, pf.prExt.pr.nodeId.toString, getComment)
              WalletApp.lnUrlPayBag.saveLink(info)
            }
          }
        }
      }

      override val alert: AlertDialog = {
        val text = getString(dialog_lnurl_pay).format(data.callbackUri.getHost, s"<br><br>${data.meta.textPlain}")
        val title = titleBodyAsViewBuilder(text.asColoredView(R.color.cardLightning), manager.content)
        mkCheckFormNeutral(send, none, neutral, title, dialog_ok, dialog_cancel, dialog_split)
      }

      private def getFinal(amount: MilliSatoshi) = LNUrl level2DataResponse {
        val ids1 = if (expectedIds.wantsRandomKey) List("application/pubkey", randKey.publicKey.toString) :: Nil else Nil
        val ids2 = expectedIds.wantsAuth.filter(_ => manager.attachIdentity.isChecked).map(_.getRecord(lnUrl.uri.getHost) :: ids1) getOrElse ids1

        val base1 = data.callbackUri.buildUpon.appendQueryParameter("amount", amount.toLong.toString)
        val base2 = if (ids2.nonEmpty) base1.appendQueryParameter("payerid", ids2.toJson.compactPrint) else base1
        if (manager.resultExtraInput.isDefined) base2.appendQueryParameter("comment", getComment) else base2
      } map { rawResponse =>
        val payRequestFinal = to[PayRequestFinal](rawResponse)
        val descriptionHashOpt = payRequestFinal.prExt.pr.description.right.toOption

        def continueLnurlFlow: PayRequestFinal = {
          require(payRequestFinal.prExt.pr.amountOpt.contains(amount), s"Payment amount mismatch, requested by wallet=$amount, provided in invoice=${payRequestFinal.prExt.pr.amountOpt}")
          payRequestFinal.modify(_.successAction.each.domain).setTo(data.callbackUri.getHost.asSome)
        }

        if (descriptionHashOpt.contains(data.metaDataHash)) continueLnurlFlow
        else {
          // Show warning when there is no metadata or mismatch takes place
          // https://github.com/lnurl/luds/pull/234
          UITask {
            snack(contentWindow, getString(confirm_ignoring_metadata_mismatch).html, dialog_ok, _.dismiss) foreach { snackbar =>
              // Optional: Add any additional snackbar handling here
              snackbar.show()
            }
          }.run
          continueLnurlFlow
        }
    }

      manager.updateText(minSendable)
      expectedIds.wantsAuth.foreach { expectedAuth =>
        manager.attachIdentity.setChecked(expectedAuth.isMandatory)
        manager.attachIdentity.setEnabled(!expectedAuth.isMandatory)
        setVis(isVisible = true, manager.attachIdentity)
      }

      data.commentAllowed.foreach { limit =>
        manager.extraInputLayout.setCounterEnabled(true)
        manager.extraInputLayout.setCounterMaxLength(limit)
      }
    }
  }

  def paymentAdapterDataChanged: TimerTask = UITask {
    setVis(isVisible = relayedPreimageInfos.nonEmpty, walletCards.relayedPayments)
    setVis(isVisible = lnUrlPayLinks.nonEmpty, walletCards.payMarketLinks)
    setVis(isVisible = hasItems && !isSearchOn, walletCards.listCaption)
    setVis(isVisible = !WalletApp.seedBackupConfirmed, walletCards.recoveryPhrase)
    paymentsAdapter.notifyDataSetChanged
  }

  def confirmSeedBackup(words: List[String]): Unit = {
    val positions = Random.shuffle(words.indices.toList).take(3).sorted

    val body = getLayoutInflater.inflate(R.layout.frag_seed_confirm, null)
    val wordsContainer = body.findViewById(R.id.seedConfirmWords).asInstanceOf[LinearLayout]
    val buttonsView = new ChainButtonsView(body)

    val fields = positions.map { idx =>
      val (container, extraInputLayout, extraInput) = singleInputPopup
      // Same margin on both sides, so a field is as wide as a title and buttons
      container.setPaddingRelative(container.getPaddingStart, container.getPaddingTop, container.getPaddingStart, container.getPaddingBottom)
      extraInputLayout.setHint(getString(seed_confirm_word_hint).format(idx + 1))
      makeSensitive(extraInput)
      wordsContainer.addView(container)
      (idx, extraInputLayout, extraInput)
    }

    val builder = titleBodyAsViewBuilder(getString(seed_confirm_title).asDefView, body)
    // Buttons are a part of a body here, same as when a transaction is confirmed
    val alert = mkCheckForm(none, none, builder, okRes = -1, noRes = -1, hasSecrets = true)

    def checkWords: Unit = {
      val (correct, wrong) = fields.partition { case (idx, _, input) =>
        input.getText.toString.trim.equalsIgnoreCase(words(idx))
      }

      // Clear the ones which have been fixed since the last attempt, along with a space which an error takes
      for ((_, extraInputLayout, _) <- correct) extraInputLayout.setErrorEnabled(false)
      for ((_, extraInputLayout, _) <- wrong) extraInputLayout.setError(me getString seed_confirm_wrong)

      if (wrong.isEmpty) {
        WalletApp.app.prefs.edit.putBoolean(WalletApp.SEED_BACKUP_CONFIRMED, true).commit
        setVis(isVisible = false, walletCards.recoveryPhrase)
        alert.dismiss
        snack(walletCards.recoveryPhrase, me getString seed_confirm_success, dialog_ok, _.dismiss)
      }
    }

    setVis(isVisible = false, buttonsView.chainEditButton)
    buttonsView.chainNextButton setOnClickListener onButtonTap(checkWords)
    buttonsView.chainCancelButton setOnClickListener onButtonTap(alert.dismiss)
  }

  // Payment actions

  def resolveAction(theirPreimage: ByteVector32, paymentAction: PaymentAction): Unit = paymentAction match {
    case data: MessageAction => mkCheckFormNeutral(_.dismiss, none, _ => share(data.message), actionPopup(data.finalMessage.html, data), dialog_ok, noRes = -1, dialog_share)
    case data: UrlAction => mkCheckFormNeutral(_ => browse(data.url), none, _ => share(data.url), actionPopup(data.finalMessage.html, data), dialog_open, dialog_cancel, dialog_share)
    case data: AESAction => showAesAction(theirPreimage, data) getOrElse mkCheckForm(_.dismiss, none, actionPopup(getString(dialog_lnurl_decrypt_fail), data), dialog_ok, noRes = -1)
  }

  private def showAesAction(preimage: ByteVector32, aes: AESAction) = Try {
    val secret = SQLiteData byteVecToString AES.decode(data = aes.ciphertextBytes, key = preimage.toArray, initVector = aes.ivBytes)
    val msg = if (secret.length > 36) s"${aes.finalMessage}<br><br><tt>$secret</tt><br>" else s"${aes.finalMessage}<br><br><tt><big>$secret</big></tt><br>"
    mkCheckFormNeutral(_.dismiss, none, _ => share(secret), actionPopup(msg.html, aes), dialog_ok, dialog_cancel, dialog_share)
  }

  private def actionPopup(msg: CharSequence, action: PaymentAction) = {
    val fromVendor = action.domain.map(site => s"<br><br><b>$site</b>").getOrElse(new String)
    val title = getString(dialog_lnurl_from_vendor).format(fromVendor).asDefView
    new AlertDialog.Builder(me).setCustomTitle(title).setMessage(msg)
  }

  def notifyAndBroadcastDetailed(fromWallet: ElectrumEclairWallet, tx: Transaction): Future[BroadcastResult] = {
    UITask(WalletApp.app quickToast pctCollected.head).run
    fromWallet.broadcastDetailed(tx)
  }

  def notifyAndBroadcast(fromWallet: ElectrumEclairWallet, tx: Transaction): Future[Boolean] = {
    notifyAndBroadcastDetailed(fromWallet, tx).map(_.isAccepted)
  }
}
