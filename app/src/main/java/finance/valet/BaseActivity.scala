package finance.valet

import java.io.{File, FileOutputStream}
import java.lang.{Integer => JInt}
import java.util.concurrent.TimeUnit

import android.content.pm.PackageManager
import android.content.{DialogInterface, Intent}
import android.graphics.Bitmap.Config.ARGB_8888
import android.graphics.{Bitmap, Color}
import android.net.Uri
import android.os.{Build, Bundle}
import android.text.method.LinkMovementMethod
import android.text.{Editable, InputType, Spanned, TextUtils, TextWatcher}
import android.view.View.OnClickListener
import android.view.inputmethod.EditorInfo
import android.view.{View, ViewGroup, WindowManager}
import android.widget._
import androidx.appcompat.app.{AlertDialog, AppCompatActivity}
import androidx.appcompat.widget.AppCompatButton
import androidx.cardview.widget.CardView
import androidx.core.app.ActivityCompat
import androidx.core.content.{ContextCompat, FileProvider}
import androidx.core.view.{OnApplyWindowInsetsListener, ViewCompat, WindowInsetsCompat}
import androidx.recyclerview.widget.RecyclerView
import finance.valet.BaseActivity.StringOps
import finance.valet.Colors._
import finance.valet.R.string._
import finance.valet.sheets.HasUrDecoder
import com.chauthai.swipereveallayout.SwipeRevealLayout
import com.cottacush.android.currencyedittext.CurrencyEditText
import com.google.android.material.slider.Slider
import com.google.android.material.snackbar.{BaseTransientBottomBar, Snackbar}
import com.google.android.material.textfield.TextInputLayout
import com.google.common.cache.{Cache, CacheBuilder}
import com.google.zxing.qrcode.QRCodeWriter
import com.google.zxing.qrcode.decoder.ErrorCorrectionLevel
import com.google.zxing.{BarcodeFormat, EncodeHintType}
import com.guardanis.applock.AppLock
import com.journeyapps.barcodescanner.{BarcodeResult, BarcodeView}
import com.ornach.nobobutton.NoboButton
import com.softwaremill.quicklens._
import com.sparrowwallet.hummingbird.registry.CryptoPSBT
import com.sparrowwallet.hummingbird.{UR, UREncoder}
import fr.acinq.bitcoin._
import fr.acinq.eclair._
import fr.acinq.eclair.blockchain.electrum.ElectrumEclairWallet
import fr.acinq.eclair.blockchain.fee.{FeeratePerByte, FeeratePerKw}
import fr.acinq.eclair.payment.Bolt11Invoice
import fr.acinq.eclair.transactions.Transactions
import fr.acinq.eclair.wire.ChannelReestablish
import immortan._
import immortan.crypto.Tools._
import immortan.utils._
import org.apmem.tools.layouts.FlowLayout
import rx.lang.scala.{Observable, Subscription}

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future
import scala.concurrent.duration._
import scala.language.implicitConversions
import scala.util.{Failure, Success, Try}


object BaseActivity {
  final val COMMUNITY_URL = "https://t.me/StandardSatsCommunity"

  object AddressPresentation {
    private[this] val groupedSeparator = "\u0020"
    // Display-only eligibility for already validated addresses; this is not checksum/network validation.
    private[this] val syntacticBech32Address = "^(bc1|tb1|bcrt1)[ac-hj-np-z02-9]{10,}$".r
    private[this] val syntacticBase58Address = "^[13mn2][123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz]{10,}$".r

    private def normalized(raw: String): String = Option(raw).map(_.trim).getOrElse("")

    def isDisplayEligibleAddress(raw: String): Boolean = {
      val candidate = normalized(raw)
      candidate.nonEmpty && (
        syntacticBech32Address.pattern.matcher(candidate).matches ||
        syntacticBase58Address.pattern.matcher(candidate).matches
      )
    }

    // Compatibility alias; not a payment validator.
    def isSupported(raw: String): Boolean = isDisplayEligibleAddress(raw)

    // Display helper only: never use grouped output as payment/copy/share payload.
    // Clipboard/share consumers must use the original raw address/URI value.
    def groupedFull(raw: String): String = {
      val candidate = normalized(raw)
      if (candidate.isEmpty) ""
      else if (isDisplayEligibleAddress(candidate)) candidate.grouped(4).mkString(groupedSeparator)
      else candidate
    }

    def accessibilityFull(raw: String): String = normalized(raw)

    def receiveReadableAddress(raw: String): String = groupedFull(raw)

    def receiveReadableText(raw: String, label: Option[String], humanAmount: Option[String]): String = {
      val readableAddress = receiveReadableAddress(raw)
      (label, humanAmount) match {
        case Some(textLabel) ~ Some(textAmount) => s"$readableAddress<br><br>$textLabel<br><br>$textAmount"
        case None ~ Some(textAmount) => s"$readableAddress<br><br>$textAmount"
        case Some(textLabel) ~ None => s"$readableAddress<br><br>$textLabel"
        case _ => readableAddress
      }
    }

    private def plainAccessibilitySegment(raw: String): String = {
      val noBreakTags = normalized(raw).replaceAll("(?i)<br\\s*/?>", " ")
      val noTags = noBreakTags.replaceAll("<[^>]+>", "")
      val decoded = noTags
        .replace("&nbsp;", " ")
        .replace("&#160;", " ")
        .replace("&amp;", "&")
        .replace("&lt;", "<")
        .replace("&gt;", ">")
        .replace("&quot;", "\"")
        .replace("&#39;", "'")
        .replace("&#8230;", "…")
      decoded.replaceAll("\\s+", " ").trim
    }

    def receiveAccessibilityText(raw: String, label: Option[String], humanAmount: Option[String]): String = {
      val address = accessibilityFull(raw)
      val details = Seq(label, humanAmount).flatten.map(plainAccessibilitySegment).filter(_.nonEmpty)
      if (details.isEmpty) address else (address +: details).mkString(", ")
    }

    // Copy/share/QR payload helper: returns exact raw address or exact URI string.
    // Never returns grouped display text.
    def receivePayload(address: String, uri: String, hasAmountOrLabel: Boolean): String =
      if (hasAmountOrLabel) uri else address

    def closeReadableAddress(raw: String): String = groupedFull(raw)

    case class ConfirmDestination(raw: String, amount: Option[MilliSatoshi]) {
      val grouped: String = groupedFull(raw)
      val accessibility: String = accessibilityFull(raw)
    }

    def confirmDestination(raw: String, amount: Option[MilliSatoshi]): ConfirmDestination = ConfirmDestination(raw, amount)

    def confirmDestinations(destinations: Seq[(String, Option[MilliSatoshi])]): Seq[ConfirmDestination] =
      destinations.map { case raw ~ amount => confirmDestination(raw, amount) }

    def shouldShowPerDestinationAmounts(destinations: Seq[ConfirmDestination]): Boolean = destinations.size > 1

    def sendTransactionInlineTitle(baseTitle: String, walletLabel: String): String = {
      val base = normalized(baseTitle)
      val wallet = normalized(walletLabel)
      if (wallet.isEmpty) base else s"$base $wallet"
    }

    def sendTransactionDestinationLine(prefix: String, rawDestination: String): String = {
      val safePrefix = normalized(prefix)
      val raw = normalized(rawDestination)
      if (raw.isEmpty) safePrefix else s"$safePrefix $raw"
    }

    def sendTransactionTitleCaption(baseTitle: String, label: Option[String], message: Option[String]): String = {
      val labelLine = label.map(text => s"<br><br><b>$text</b>").getOrElse(new String)
      val messageLine = message.map(text => s"<br><i>$text<i>").getOrElse(new String)
      baseTitle + labelLine + messageLine
    }

    def verifiedSingleConfirmDestination[K](
      rawDestination: String,
      toKey: String => K,
      actualOutputs: Map[K, Satoshi]
    ): Either[String, ConfirmDestination] = {
      val expectedKey = toKey(rawDestination)
      val expectedAmount = actualOutputs.get(expectedKey)

      if (actualOutputs.size != 1 || expectedAmount.isEmpty) Left("Could not verify destination output in transaction preview")
      else Right(confirmDestination(rawDestination, expectedAmount.map(_.toMilliSatoshi)))
    }

    def verifiedBatchConfirmDestinations[K](
      rawDestinations: Seq[(String, Satoshi)],
      toKey: String => K,
      actualOutputs: Map[K, Satoshi]
    ): Either[String, Seq[ConfirmDestination]] = {
      val groupedByKey = rawDestinations.groupBy { case raw ~ _ => toKey(raw) }
      val hasAmbiguousDuplicates = groupedByKey.exists { case _ ~ rows => rows.size > 1 }

      if (hasAmbiguousDuplicates) Left("Could not verify destination outputs in batch transaction preview")
      else {
        val expectedOutputs = rawDestinations.map { case raw ~ amount => toKey(raw) -> amount }.toMap

        if (expectedOutputs != actualOutputs) Left("Could not verify destination outputs in batch transaction preview")
        else Right(rawDestinations.map {
          case raw ~ _ =>
            val key = toKey(raw)
            confirmDestination(raw, actualOutputs.get(key).map(_.toMilliSatoshi))
        })
      }
    }
  }

  implicit class StringOps(source: String) {
    def html: Spanned = android.text.Html.fromHtml(source, 0)
    def humanFour: String = source.grouped(4).mkString(s"\u0020")

    def short: String = {
      val secondFirst = source.slice(4, 8)
      val doubleSmall = "<sup><small><small>&#8230;</small></small></sup>"
      s"${source take 4}&#160;$secondFirst&#160;$doubleSmall&#160;${source takeRight 4}"
    }
  }

  def totalBalance: MilliSatoshi = {
    val chainBalances = LNParams.chainWallets.wallets.map(_.info.balanceWithChange)
    Channel.totalBalance(LNParams.cm.all.values) + chainBalances.sum
  }
}

object Colors {
  val cardIn: String = "#" + WalletApp.app.getResources.getString(R.color.colorAccent).substring(3)
  val cardOut: String = "#" + WalletApp.app.getResources.getString(R.color.cardOutText).substring(3)
  val cardZero: String = "#" + WalletApp.app.getResources.getString(R.color.cardZeroText).substring(3)
  val totalZero: String = "#" + WalletApp.app.getResources.getString(R.color.totalZeroText).substring(3)
  val btcCardZero: String = "#" + WalletApp.app.getResources.getString(R.color.btcCardZeroText).substring(3)
  val lnCardZero: String = "#" + WalletApp.app.getResources.getString(R.color.lnCardZeroText).substring(3)
}

trait ExternalDataChecker {
  def checkExternalData(onNothing: Runnable): Unit
  val noneRunnable: Runnable = new Runnable { def run: Unit = none }
}

trait ChoiceReceiver {
  def onChoiceMade(tag: AnyRef, pos: Int): Unit
}

trait BaseActivity extends AppCompatActivity { me =>
  lazy val qrSize: Int = getResources.getDimensionPixelSize(R.dimen.qr_size)
  val nothingUsefulTask: Runnable = UITask(WalletApp.app quickToast error_nothing_useful)
  val timer: java.util.Timer = new java.util.Timer

  val goTo: Class[_] => Any = target => {
    this startActivity new Intent(me, target)
    InputParser.DoNotEraseRecordedValue
  }

  def goToWithValue(target: Class[_], value: Any): Any = {
    // Utility method in case if target expects a value
    InputParser.value = value
    goTo(target)
  }

  val exitTo: Class[_] => Any = target => {
    this startActivity new Intent(me, target)
    runAnd(InputParser.DoNotEraseRecordedValue)(finish)
  }

  def START(state: Bundle): Unit

  override def onCreate(savedActivityState: Bundle): Unit = {
    Thread setDefaultUncaughtExceptionHandler new UncaughtHandler(me)
    super.onCreate(savedActivityState)
    START(savedActivityState)

    if (Build.VERSION.SDK_INT >= Build.VERSION_CODES.VANILLA_ICE_CREAM) {
      val content: View = findViewById(android.R.id.content)
      // An edge-to-edge window is not resized for the keyboard, so content makes room for it unless the activity uses adjustNothing
      val adjustMode = getWindow.getAttributes.softInputMode & WindowManager.LayoutParams.SOFT_INPUT_MASK_ADJUST
      val keyboard = if (adjustMode == WindowManager.LayoutParams.SOFT_INPUT_ADJUST_NOTHING) 0 else WindowInsetsCompat.Type.ime
      ViewCompat.setOnApplyWindowInsetsListener(content, new OnApplyWindowInsetsListener {
        override def onApplyWindowInsets(view: View, insets: WindowInsetsCompat): WindowInsetsCompat = {
          val safe = insets.getInsets(WindowInsetsCompat.Type.systemBars | WindowInsetsCompat.Type.displayCutout | keyboard)
          view.setPadding(safe.left, safe.top, safe.right, safe.bottom)
          insets
        }
      })
      ViewCompat.requestApplyInsets(content)
    }
  }

  override def onDestroy: Unit = {
    super.onDestroy
    timer.cancel
  }

  // Helpers

  def bringChainWalletChooser(title: TitleView)(onWalletSelected: ElectrumEclairWallet => Unit): Unit = {
    val cardsContainer = getLayoutInflater.inflate(R.layout.frag_linear_layout, null).asInstanceOf[LinearLayout]
    val alert = mkCheckForm(_.dismiss, none, titleBodyAsViewBuilder(title.view, cardsContainer), dialog_cancel, -1)
    addFlowChip(title.flow, getString(choose_wallet), R.drawable.border_yellow)

    val chooser: ChainWalletCards = new ChainWalletCards(me) {
      override def onWalletTap(wallet: ElectrumEclairWallet): Unit = {
        onWalletSelected(wallet)
        alert.dismiss
      }

      override def onLabelTap(wallet: ElectrumEclairWallet): Unit = alert.dismiss
      override def onRemoveTap(wallet: ElectrumEclairWallet): Unit = alert.dismiss
      override def onCoinControlTap(wallet: ElectrumEclairWallet): Unit = alert.dismiss
      val holder: LinearLayout = cardsContainer
    }

    chooser.init(LNParams.chainWallets.usableWallets)
    chooser.update(LNParams.chainWallets.usableWallets)
    chooser.unPad(LNParams.chainWallets.usableWallets)
  }

  private def titleViewFromUri(uri: BitcoinUri, titleRes: Int): TitleView = {
    val caption = BaseActivity.AddressPresentation.sendTransactionTitleCaption(getString(titleRes), uri.label, uri.message)
    val title = new TitleView(caption)

    for (amount <- uri.amount) {
      val amountHuman = WalletApp.denom.parsedWithSign(amount, cardIn, cardZero)
      val requested = getString(dialog_ln_requested).format(amountHuman)
      addFlowChip(title.flow, requested, R.drawable.border_yellow)
    }

    title
  }

  def titleViewFromUri(uri: BitcoinUri): TitleView = titleViewFromUri(uri, dialog_send_transaction)

  def confirmTitleViewFromUri(uri: BitcoinUri): TitleView = titleViewFromUri(uri, dialog_confirm_transaction)

  private def sendWalletBadge(walletLabel: String): String = {
    val safeWalletLabel = TextUtils.htmlEncode(Option(walletLabel).map(_.trim).getOrElse(""))
    getString(dialog_send_btc_from).format(safeWalletLabel)
  }

  def sendEditTitleViewFromUri(uri: BitcoinUri, walletLabel: String): TitleView = {
    val caption = BaseActivity.AddressPresentation.sendTransactionTitleCaption(getString(dialog_send_transaction), uri.label, uri.message)
    val title = new TitleView(caption)
    title.configureDestinationSubtitle(uri.address)
    val walletBadge = sendWalletBadge(walletLabel)
    addFlowChip(title.flow, walletBadge, R.drawable.border_yellow)

    for (amount <- uri.amount) {
      val amountHuman = WalletApp.denom.parsedWithSign(amount, cardIn, cardZero)
      val requested = getString(dialog_ln_requested).format(amountHuman)
      addFlowChip(title.flow, requested, R.drawable.border_yellow)
    }

    title
  }

  def sendEditTitleViewForBatch(walletLabel: String): TitleView = {
    val title = new TitleView(getString(dialog_send_transaction))
    val walletBadge = sendWalletBadge(walletLabel)
    addFlowChip(title.flow, walletBadge, R.drawable.border_yellow)
    title
  }

  def chainWalletBackground(wallet: ElectrumEclairWallet): Int = if (wallet.isBuiltIn) R.color.cardBitcoinModern else R.color.cardBitcoinLegacy
  def chainWalletNotice(wallet: ElectrumEclairWallet): Option[Int] = if (wallet.hasFingerprint) Some(hardware_wallet) else if (!wallet.isSigning) Some(watching_wallet) else None
  def browse(maybeUri: String): Unit = try me startActivity new Intent(Intent.ACTION_VIEW, Uri parse maybeUri) catch { case exception: Throwable => me onFail exception }

  // Referenced by name from frag_wallet_cards.xml via android:onClick, so keep the
  // signature as-is. Passing null is fine and means "nothing to hide afterwards".
  def bringCommunityLink(view: View): Unit = {
    WalletApp.app.prefs.edit.putBoolean(WalletApp.SHOW_COMMUNITY, false).commit
    me browse BaseActivity.COMMUNITY_URL
    if (null != view) view.setVisibility(View.GONE)
  }

  def share(text: CharSequence): Unit = startActivity {
    val shareAction = (new Intent).setAction(Intent.ACTION_SEND)
    shareAction.setType("text/plain").putExtra(Intent.EXTRA_TEXT, text)
  }

  // Words are only loaded while they are shown, a given function gets them once user has closed the dialog
  def viewRecoveryCode(afterDismiss: List[String] => Unit): Unit = WalletApp.extDataBag.tryGetSecret match {
    case Failure(error) => me onFail error

    case Success(secret) =>
      val content = new TitleView(me getString settings_view_revocery_phrase_ext)
      protectSecrets(new AlertDialog.Builder(me).setView(content.asDefView).create, afterDismiss(secret.mnemonic)).show

      // Seed words are display-only here and must never end up in the clipboard
      for (mnemonicWord ~ mnemonicIndex <- secret.mnemonic.zipWithIndex) {
        val item = s"<font color=$cardZero>${mnemonicIndex + 1}</font> $mnemonicWord"
        addFlowChip(content.flow, item, R.drawable.border_green, _ => ())
      }
  }

  // A dialog has a window of its own which does not get flags of an activity, so both are protected from screenshots and screen sharing for as long as a dialog is there
  // This must be called before a dialog is shown
  def protectSecrets(alert: AlertDialog, afterDismiss: => Unit): AlertDialog = {
    val secure = WindowManager.LayoutParams.FLAG_SECURE
    for (window <- getWindow :: alert.getWindow :: Nil) window.setFlags(secure, secure)

    alert setOnDismissListener new DialogInterface.OnDismissListener {
      override def onDismiss(dialog: DialogInterface): Unit = {
        getWindow.clearFlags(secure)
        afterDismiss
      }
    }

    alert
  }

  // What is typed here must not get to a dictionary of a keyboard, to an autofill service or to a saved state of an activity
  def makeSensitive(input: EditText): Unit = {
    val typeface = input.getTypeface
    input.setInputType(InputType.TYPE_CLASS_TEXT | InputType.TYPE_TEXT_VARIATION_VISIBLE_PASSWORD | InputType.TYPE_TEXT_FLAG_NO_SUGGESTIONS)
    // A password input type switches to a monospace font
    input.setTypeface(typeface)
    if (Build.VERSION.SDK_INT >= Build.VERSION_CODES.O) input.setImportantForAutofill(View.IMPORTANT_FOR_AUTOFILL_NO)
    input.setImeOptions(input.getImeOptions | EditorInfo.IME_FLAG_NO_PERSONALIZED_LEARNING)
    input.setSaveEnabled(false)
  }

  // Snackbar

  def snack(parent: View, msg: CharSequence, res: Int): Try[Snackbar] = Try {
    val snack: Snackbar = Snackbar.make(parent, msg, BaseTransientBottomBar.LENGTH_INDEFINITE)
    snack.getView.findViewById(com.google.android.material.R.id.snackbar_text).asInstanceOf[TextView].setMaxLines(5)
    snack
  }

  def snack(parent: View, msg: CharSequence, res: Int, fun: Snackbar => Unit): Try[Snackbar] = snack(parent, msg, res) map { snack =>
    val listener = onButtonTap(fun apply snack)
    snack.setAction(res, listener).show
    snack
  }

  // Listener helpers

  def onButtonTap(fun: => Unit): OnClickListener = new OnClickListener {
    def onClick(view: View): Unit = fun
  }

  def onTextChange(fun: String => Unit): TextWatcher = new TextWatcher {
    override def onTextChanged(c: CharSequence, x: Int, y: Int, z: Int): Unit = fun(c.toString)
    override def beforeTextChanged(s: CharSequence, x: Int, y: Int, z: Int): Unit = none
    override def afterTextChanged(e: Editable): Unit = none
  }

  def runInFutureProcessOnUI[T](fun: => T, no: Throwable => Unit)(ok: T => Unit): Unit = runFutureProcessOnUI[T](Future(fun), no)(ok)

  def runFutureProcessOnUI[T](fun: Future[T], no: Throwable => Unit)(ok: T => Unit): Unit = fun onComplete {
    case Success(result) => UITask(ok apply result).run case Failure(error) => UITask(no apply error).run
  }

  def setVis(isVisible: Boolean, view: View): Unit = {
    val nextMode = if (isVisible) View.VISIBLE else View.GONE
    if (view.getVisibility != nextMode) view.setVisibility(nextMode)
  }

  def setVisMany(items: (Boolean, View)*): Unit = {
    for (isVisible ~ view <- items) setVis(isVisible, view)
  }

  def UITask(fun: => Any): java.util.TimerTask = {
    val runnableExec = new Runnable { override def run: Unit = fun }
    new java.util.TimerTask { def run: Unit = me runOnUiThread runnableExec }
  }

  def RepeatUITask(dt: Long, fun: => Any): java.util.Timer = {
    val t = new java.util.Timer()
    val runnableExec = new Runnable { override def run: Unit = fun }
    val task = new java.util.TimerTask {
      def run: Unit = me runOnUiThread runnableExec
    }
    t.schedule(task, 0L, dt)
    t
  }

  def selectorList(listAdapter: ListAdapter): ListView = {
    val list = getLayoutInflater.inflate(R.layout.frag_selector_list, null).asInstanceOf[ListView]
    list.setAdapter(listAdapter)
    list
  }

  // Builders

  def clickableTextField(view: View): TextView = {
    val field: TextView = view.asInstanceOf[TextView]
    field setMovementMethod LinkMovementMethod.getInstance
    field
  }

  def titleBodyAsViewBuilder(title: View, body: View): AlertDialog.Builder =
    new AlertDialog.Builder(me).setCustomTitle(title).setView(body)

  def onFail(error: String): Unit = UITask {
    val bld = titleBodyAsViewBuilder(null, error.asDefView)
    val bld1 = bld.setPositiveButton(dialog_ok, null)
    showForm(bld1.create)
  }.run

  def onFail(error: Throwable): Unit = error match {
    case exc if exc.getCause.isInstanceOf[java.io.InterruptedIOException] =>
    case _ => onFail(WalletApp.app.userFacingError(error))
  }

  def getPositiveButton(alert: AlertDialog): Button = alert.getButton(DialogInterface.BUTTON_POSITIVE)

  def getNegativeButton(alert: AlertDialog): Button = alert.getButton(DialogInterface.BUTTON_NEGATIVE)

  def getNeutralButton(alert: AlertDialog): Button = alert.getButton(DialogInterface.BUTTON_NEUTRAL)

  def mkCheckForm(ok: AlertDialog => Unit, no: => Unit, bld: AlertDialog.Builder, okRes: Int, noRes: Int, hasSecrets: Boolean = false): AlertDialog = {
    // Create alert dialog where NEGATIVE button removes a dialog AND calls a respected provided function
    // both POSITIVE and NEGATIVE buttons may be omitted by providing -1 as their resource ids
    if (-1 != noRes) bld.setNegativeButton(noRes, null)
    if (-1 != okRes) bld.setPositiveButton(okRes, null)
    val created = bld.create
    val alert = showForm(if (hasSecrets) protectSecrets(created, none) else created)

    val posAct = onButtonTap {
      ok(alert)
    }

    val negAct = onButtonTap {
      alert.dismiss
      no
    }

    if (-1 != noRes) getNegativeButton(alert) setOnClickListener negAct
    if (-1 != okRes) getPositiveButton(alert) setOnClickListener posAct
    alert
  }

  def mkCheckFormNeutral(ok: AlertDialog => Unit, no: => Unit, neutral: AlertDialog => Unit, bld: AlertDialog.Builder, okRes: Int, noRes: Int, neutralRes: Int): AlertDialog = {

    if (-1 != neutralRes) bld.setNeutralButton(neutralRes, null)
    val alert = mkCheckForm(ok, no, bld, okRes, noRes)

    val neutralAct = onButtonTap {
      neutral(alert)
    }

    // Extend base dialog with a special NEUTRAL button, may be omitted by providing -1
    if (-1 != neutralRes) getNeutralButton(alert) setOnClickListener neutralAct
    alert
  }

  def showForm(alertDialog: AlertDialog): AlertDialog = {
    // Display dialog taking into account that host activity may not be there
    // Popup window is not cancellable on touch outside and may be width-limited

    try {
      alertDialog.show
      // First, limit popup window width in case if this is a tablet, then make sure it does not blow up if called on destroyed activity
      if (WalletApp.app.scrWidth > 2.3) alertDialog.getWindow.setLayout(WalletApp.app.maxDialog.toInt, ViewGroup.LayoutParams.WRAP_CONTENT)
      clickableTextField(alertDialog findViewById android.R.id.message)
      alertDialog.setCanceledOnTouchOutside(false)
    } catch none
    alertDialog
  }

  // Scanner

  final val scannerRequestCode = 101
  private var pendingScanner = Option.empty[sheets.ScannerBottomSheet]

  def callScanner(sheet: sheets.ScannerBottomSheet): Unit = {
    val allowed = ContextCompat.checkSelfPermission(me, android.Manifest.permission.CAMERA) == PackageManager.PERMISSION_GRANTED
    if (!allowed) {
      pendingScanner = sheet.asSome
      ActivityCompat.requestPermissions(me, Array(android.Manifest.permission.CAMERA), scannerRequestCode)
    } else {
      pendingScanner = None
      sheet.show(getSupportFragmentManager, "scanner-bottom-sheet-fragment")
    }
  }

  override def onRequestPermissionsResult(requestCode: Int, permissions: Array[String], grantResults: Array[Int]): Unit = {
    super.onRequestPermissionsResult(requestCode, permissions, grantResults)
    if (requestCode == scannerRequestCode) {
      val sheet = pendingScanner
      pendingScanner = None
      val granted = grantResults.headOption.contains(PackageManager.PERMISSION_GRANTED)
      for (scanner <- sheet) if (granted) callScanner(scanner) else WalletApp.app.quickToast(R.string.error_camera_permission)
    }
  }

  def addFlowChip(flow: FlowLayout, chipText: String, backgroundRes: Int, shareText: Option[String] = None): TextView = {
    def copyText(defText: String): Unit = WalletApp.app.copy(shareText getOrElse defText)
    addFlowChip(flow, chipText, backgroundRes, copyText _)
  }

  def addFlowChip(flow: FlowLayout, chipText: String, backgroundRes: Int, onTap: String => Unit): TextView = {
    val text = getLayoutInflater.inflate(R.layout.frag_chip_text, flow, false).asInstanceOf[TextView]
    text setOnClickListener onButtonTap(onTap apply text.getText.toString)
    text.setBackgroundResource(backgroundRes)
    flow.setVisibility(View.VISIBLE)
    text.setText(chipText.html)
    flow.addView(text)
    text
  }

  def showKeys(input: EditText): Unit = {
    // Popup forms can't show keyboard immediately due to animation, so delay it a bit
    def process: Unit = runAnd(input.requestFocus)(WalletApp.app showKeys input)
    timer.schedule(UITask(process), 225)
  }

  def singleInputPopup: (View, TextInputLayout, EditText) = {
    val container: View = getLayoutInflater.inflate(R.layout.frag_hint_input, null, false)
    val extraInputLayout = container.findViewById(R.id.extraInputLayout).asInstanceOf[TextInputLayout]
    val extraInput = container.findViewById(R.id.extraInput).asInstanceOf[EditText]
    (container, extraInputLayout, extraInput)
  }

  // Rich popup title

  implicit class TitleView(titleText: String) {
    val view: LinearLayout = getLayoutInflater.inflate(R.layout.frag_top_tip, null).asInstanceOf[LinearLayout]
    val flow: FlowLayout = view.findViewById(R.id.tipExtraTags).asInstanceOf[FlowLayout]
    val backArrow: ImageView = view.findViewById(R.id.backArrow).asInstanceOf[ImageView]
    val tipTitle: TextView = clickableTextField(view findViewById R.id.tipTitle)
    val tipSubtitle: TextView = clickableTextField(view findViewById R.id.tipSubtitle)
    private var subtitleLayoutListener: View.OnLayoutChangeListener = _
    tipTitle.setText(titleText.html)

    def configureDestinationSubtitle(rawDestination: String): Unit = {
      val prefix = getString(dialog_send_btc_to_prefix)
      val fullLine = BaseActivity.AddressPresentation.sendTransactionDestinationLine(prefix, rawDestination)
      tipSubtitle.setVisibility(View.VISIBLE)
      tipSubtitle.setTextIsSelectable(false)
      tipSubtitle.setSingleLine(true)
      tipSubtitle.setHorizontallyScrolling(true)
      tipSubtitle.setMaxLines(1)
      tipSubtitle.setTextDirection(View.TEXT_DIRECTION_LTR)
      tipSubtitle.setLayoutDirection(View.LAYOUT_DIRECTION_LTR)
      tipSubtitle.setEllipsize(TextUtils.TruncateAt.MIDDLE)
      tipSubtitle.setContentDescription(fullLine)

      def renderForWidth(): Unit = {
        val available = tipSubtitle.getWidth - tipSubtitle.getPaddingLeft - tipSubtitle.getPaddingRight
        if (available > 0) {
          val raw = Option(rawDestination).map(_.trim).getOrElse("")
          val prefixWidth = tipSubtitle.getPaint.measureText(prefix + " ")
          val addressWidth = Math.max(0f, available.toFloat - prefixWidth)
          val ellipsized = TextUtils.ellipsize(raw, tipSubtitle.getPaint, addressWidth, TextUtils.TruncateAt.MIDDLE)
          tipSubtitle.setText(prefix + " " + ellipsized)
        } else tipSubtitle.setText(fullLine)
      }

      if (subtitleLayoutListener != null) tipSubtitle.removeOnLayoutChangeListener(subtitleLayoutListener)
      subtitleLayoutListener = new View.OnLayoutChangeListener {
        override def onLayoutChange(v: View, left: Int, top: Int, right: Int, bottom: Int, oldLeft: Int, oldTop: Int, oldRight: Int, oldBottom: Int): Unit = {
          val changedWidth = (right - left) != (oldRight - oldLeft)
          if (changedWidth) renderForWidth()
        }
      }
      tipSubtitle.addOnLayoutChangeListener(subtitleLayoutListener)
      tipSubtitle.post(new Runnable { override def run: Unit = renderForWidth() })
    }

    def asDefView: LinearLayout = {
      view.setBackgroundColor(0x22AAAAAA)
      view
    }

    def asColoredView(colorRes: Int): LinearLayout = {
      val resultColor = ContextCompat.getColor(me, colorRes)
      view.setBackgroundColor(resultColor)
      view
    }
  }

  // Fiat / BTC converter

  def updatePopupButton(button: Button, isEnabled: Boolean): Unit = {
    val alpha = if (isEnabled) 1F else 0.3F
    button.setEnabled(isEnabled)
    button.setAlpha(alpha)
  }

  class RateManager(val content: ViewGroup, extraText: Option[String], visHintRes: Int, rates: Fiat2Btc, fiatCode: String) {
    val fiatInputAmount: CurrencyEditText = content.findViewById(R.id.fiatInputAmount).asInstanceOf[CurrencyEditText]
    val inputAmount: CurrencyEditText = content.findViewById(R.id.inputAmount).asInstanceOf[CurrencyEditText]

    val fiatInputAmountHint: TextView = content.findViewById(R.id.fiatInputAmountHint).asInstanceOf[TextView]
    val inputAmountHint: TextView = content.findViewById(R.id.inputAmountHint).asInstanceOf[TextView]

    val hintFiatDenom: TextView = clickableTextField(content findViewById R.id.hintFiatDenom)
    val hintDenom: TextView = clickableTextField(content findViewById R.id.hintDenom)

    val extraInputOption: TextView = content.findViewById(R.id.extraInputOption).asInstanceOf[TextView]
    val extraInputVisibility: TextView = content.findViewById(R.id.extraInputVisibility).asInstanceOf[TextView]
    val extraInputLayout: TextInputLayout = content.findViewById(R.id.extraInputLayout).asInstanceOf[TextInputLayout]
    val extraInput: EditText = content.findViewById(R.id.extraInput).asInstanceOf[EditText]

    val attachIdentity: CheckBox = content.findViewById(R.id.attachIdentity).asInstanceOf[CheckBox]
    val holdPayment: CheckBox = content.findViewById(R.id.holdPayment).asInstanceOf[CheckBox]

    def updateText(value: MilliSatoshi): Unit = {
      val amount = WalletApp.denom.fromMsat(value).toString
      runAnd(inputAmount.requestFocus)(inputAmount setText amount)
      updateFiatInput
    }

    def bigDecimalFrom(input: CurrencyEditText): BigDecimal = BigDecimal(input.getNumericValueBigDecimal)
    def resultExtraInput: Option[String] = Option(extraInput.getText.toString).map(trimmed).filter(_.nonEmpty)
    def resultMsat: MilliSatoshi = (bigDecimalFrom(inputAmount) * WalletApp.denom.factor).toLong.msat

    def updatedFiatFromBtc: String =
      WalletApp.msatInFiat(rates, fiatCode)(resultMsat)
        .filter(0.001D <= _).map(_.toString)
        .getOrElse("0.00")

    def updatedBtcFromFiat: String =
      WalletApp.currentRate(rates, fiatCode)
        .map(perBtc => bigDecimalFrom(fiatInputAmount) / perBtc)
        .filter(0.000000001D <= _).map(Denomination.btcBigDecimal2MSat)
        .map(WalletApp.denom.fromMsat).map(_.toString)
        .getOrElse("0.00")

    def updateFiatInput: Unit = {
      fiatInputAmount setText updatedFiatFromBtc
      fiatInputAmount setMaxNumberOfDecimalDigits 2
    }

    def updateBtcInput: Unit = {
      inputAmount setText updatedBtcFromFiat
      inputAmount setMaxNumberOfDecimalDigits 8
    }

    extraText match {
      case Some(hintText) =>
        val revealExtraInputListener = onButtonTap {
          extraInputLayout.setVisibility(View.VISIBLE)
          extraInputOption.setVisibility(View.GONE)
          showKeys(extraInput)
        }

        extraInputLayout.setHint(hintText)
        extraInputOption.setText(hintText)
        extraInputVisibility.setText(visHintRes)
        extraInputOption.setOnClickListener(revealExtraInputListener)
        extraInputVisibility.setOnClickListener(revealExtraInputListener)

      case None =>
        extraInputOption.setVisibility(View.GONE)
        extraInputVisibility.setVisibility(View.GONE)
    }

    fiatInputAmount addTextChangedListener onTextChange { _ => if (fiatInputAmount.hasFocus) updateBtcInput }
    inputAmount addTextChangedListener onTextChange { _ => if (inputAmount.hasFocus) updateFiatInput }
    inputAmountHint setText WalletApp.denom.sign.toUpperCase
    fiatInputAmountHint setText fiatCode.toUpperCase
    fiatInputAmount setLocale Denomination.locale
    inputAmount setLocale Denomination.locale
  }

  class TwoSidedItem(val parent: View, firstText: CharSequence, secondText: CharSequence) {
    val secondItem: TextView = parent.findViewById(R.id.secondItem).asInstanceOf[TextView]
    val firstItem: TextView = parent.findViewById(R.id.firstItem).asInstanceOf[TextView]
    secondItem.setText(secondText)
    firstItem.setText(firstText)
  }

  class FeeView[T](from: FeeratePerByte, val content: View) {
    val feeRate: TextView = content.findViewById(R.id.feeRate).asInstanceOf[TextView]
    val txIssues: TextView = content.findViewById(R.id.txIssues).asInstanceOf[TextView]
    val bitcoinFee: TextView = content.findViewById(R.id.bitcoinFee).asInstanceOf[TextView]
    val fiatFee: TextView = content.findViewById(R.id.fiatFee).asInstanceOf[TextView]

    val customFeerate: Slider = content.findViewById(R.id.customFeerate).asInstanceOf[Slider]
    val customFeerateOption: TextView = content.findViewById(R.id.customFeerateOption).asInstanceOf[TextView]
    var worker: ThrottledWork[String, T] = _
    var rate: FeeratePerKw = _

    private def satPerVbyte(feerate: FeeratePerKw): BigDecimal = SatDenomination.fromMsat(FeeratePerByte(feerate).feerate)

    def update(feeOpt: Option[MilliSatoshi], showIssue: Boolean): Unit = {
      feeRate setText getString(dialog_fee_sat_vbyte).format(satPerVbyte(rate).bigDecimal.stripTrailingZeros.toPlainString).html
      setVisMany(feeOpt.isDefined -> bitcoinFee, feeOpt.isDefined -> fiatFee, showIssue -> txIssues)

      feeOpt.foreach { fee =>
        val humanFee = WalletApp.denom.parsedWithSign(fee, cardIn, cardZero).html
        fiatFee setText WalletApp.currentMsatInFiatHuman(fee).html
        bitcoinFee setText humanFee
      }
    }

    private val revealSlider = onButtonTap {
      val currentFeerate = satPerVbyte(rate).toFloat
      customFeerate.setValueFrom(SatDenomination.fromMsat(from.feerate).toFloat)
      customFeerate.setValueTo(currentFeerate * 10)
      customFeerate.setValue(currentFeerate)

      customFeerateOption setVisibility View.GONE
      customFeerate setVisibility View.VISIBLE
    }

    customFeerateOption.setOnClickListener(revealSlider)
    feeRate.setOnClickListener(revealSlider)

    customFeerate addOnChangeListener new Slider.OnChangeListener {
      override def onValueChange(slider: Slider, value: Float, fromUser: Boolean): Unit = {
        val feeratePerByte = FeeratePerByte(math.round(value * 1000F).toLong.msat)
        rate = FeeratePerKw(feeratePerByte)
        onRateChange
        worker addWork "SLIDER-CHANGE"
      }
    }

    // A tx which is shown at this point has another feerate
    def onRateChange: Unit = none
  }

  // Chan TX popup for signing and hardware wallets

  class ChainButtonsView(host: View) {
    val chainText: TextView = host.findViewById(R.id.chainText).asInstanceOf[TextView]
    val chainNextButton: NoboButton = host.findViewById(R.id.chainNextButton).asInstanceOf[NoboButton]
    val chainEditButton: NoboButton = host.findViewById(R.id.chainEditButton).asInstanceOf[NoboButton]
    val chainCancelButton: NoboButton = host.findViewById(R.id.chainCancelButton).asInstanceOf[NoboButton]
  }

  sealed trait HasHostView {
    val host: View
  }

  class ChainSlideshowView(val host: View) extends HasHostView {
    val chainButtonsView: ChainButtonsView = new ChainButtonsView(host)
    val qrSlideshow: ImageView = host.findViewById(R.id.qrSlideshow).asInstanceOf[ImageView]
    var subscription: Option[Subscription] = None

    def activate(psbt: Psbt): Unit = {
      val encoder = new UREncoder(new CryptoPSBT(Psbt write psbt).toUR, 200, 50, 0)
      val stringToQr: String => Bitmap = sourceChunk => QRActivity.get(sourceChunk.toUpperCase, qrSize)
      val updateView: Bitmap => Unit = sourceQrCode => UITask(qrSlideshow setImageBitmap sourceQrCode).run
      subscription = Observable.interval(0.second, 600.millis).map(_ => encoder.nextPart).map(stringToQr).subscribe(updateView).asSome
    }
  }

  class ChainReaderView(val host: View) extends HasUrDecoder with HasHostView {
    val chainButtonsView: ChainButtonsView = new ChainButtonsView(host)
    var onSignedTx: Transaction => Unit = none

    def stop: Unit = runAnd(barcodeReader.pause)(barcodeReader.stopDecoding)
    def start: Unit = runAnd(barcodeReader decodeContinuous this)(barcodeReader.resume)
    override def barcodeResult(barcodeResult: BarcodeResult): Unit = handleUR(barcodeResult.getText)
    override def onError(qrParsingError: String): Unit = runAnd(stop)(me onFail qrParsingError)
    barcodeReader = host.findViewById(R.id.qrReader).asInstanceOf[BarcodeView]
    instruction = chainButtonsView.chainText

    override def onUR(ur: UR): Unit = {
      obtainPsbt(ur).flatMap(extractBip84Tx) match {
        case Success(signedTx) => onSignedTx(signedTx)
        case Failure(why) => me onFail why
      }
    }
  }

  case class ConfirmPolicyMeta(selectedRateSatVb: String,
                               candidateVSize: Int,
                               totalFeeSat: Long)

  def renderDestinations(caption: TextView, rows: LinearLayout, destinations: Seq[BaseActivity.AddressPresentation.ConfirmDestination], showAmounts: Boolean): Unit = {
    rows.removeAllViews()

    val density = me.getResources.getDisplayMetrics.density
    val blockPadding = (density * 10).toInt
    val blockSpacing = me.getResources.getDimensionPixelSize(R.dimen.confirm_destination_spacing)

    if (destinations.nonEmpty) {
      caption.setText(if (destinations.size > 1) dialog_send_btc_confirm_destinations else dialog_send_btc_confirm_destination)

      destinations.foreach { destination =>
        val row = new LinearLayout(me)
        row.setOrientation(LinearLayout.VERTICAL)
        row.setPadding(blockPadding, blockPadding, blockPadding, blockPadding)

        val layoutParams = new LinearLayout.LayoutParams(ViewGroup.LayoutParams.MATCH_PARENT, ViewGroup.LayoutParams.WRAP_CONTENT)
        layoutParams.bottomMargin = blockSpacing
        row.setLayoutParams(layoutParams)
        row.setBackgroundResource(R.drawable.confirm_destination_block_bg)

        val addressView = new TextView(me)
        addressView.setTextAppearance(me, R.style.AddressDisplayText)
        addressView.setSingleLine(false)
        addressView.setHorizontallyScrolling(false)
        addressView.setLayoutParams(new LinearLayout.LayoutParams(ViewGroup.LayoutParams.MATCH_PARENT, ViewGroup.LayoutParams.WRAP_CONTENT))
        // Stretch the gaps between address groups so wrapped lines span the full block width
        if (Build.VERSION.SDK_INT >= Build.VERSION_CODES.O) addressView.setJustificationMode(android.text.Layout.JUSTIFICATION_MODE_INTER_WORD)
        addressView.setText(destination.grouped)
        addressView.setContentDescription(destination.accessibility)
        row.addView(addressView)

        if (showAmounts) destination.amount.foreach { amount =>
          val amountView = new TextView(me)
          amountView.setText(WalletApp.denom.parsedWithSign(amount, cardIn, cardZero).html)
          row.addView(amountView)
        }

        rows.addView(row)
      }
    }

    setVis(isVisible = destinations.nonEmpty, caption)
    setVis(isVisible = destinations.nonEmpty, rows)
  }

  class ChainConfirmView(val host: View) extends HasHostView {
    val chainButtonsView: ChainButtonsView = new ChainButtonsView(host)
    val confirmFiat = new TwoSidedItem(host.findViewById(R.id.confirmFiat), getString(dialog_send_btc_confirm_fiat), new String)
    val confirmAmount = new TwoSidedItem(host.findViewById(R.id.confirmAmount), getString(dialog_send_btc_confirm_amount), new String)
    val confirmFee = new TwoSidedItem(host.findViewById(R.id.confirmFee), getString(dialog_send_btc_confirm_fee), new String)
    val confirmRate = new TwoSidedItem(host.findViewById(R.id.confirmRate), getString(dialog_send_btc_confirm_rate), new String)
    val confirmVSize = new TwoSidedItem(host.findViewById(R.id.confirmVSize), getString(dialog_send_btc_confirm_vsize), new String)
    val confirmDestinationCaption: TextView = host.findViewById(R.id.confirmDestinationCaption).asInstanceOf[TextView]
    val confirmDestinationRows: LinearLayout = host.findViewById(R.id.confirmDestinationRows).asInstanceOf[LinearLayout]

    def renderPolicy(metaOpt: Option[ConfirmPolicyMeta]): Unit = {
      metaOpt match {
        case Some(meta) =>
          confirmRate.secondItem.setText(s"${meta.selectedRateSatVb} sat/vB")
          confirmVSize.secondItem.setText(meta.candidateVSize.toString)
          confirmRate.parent.setVisibility(View.VISIBLE)
          confirmVSize.parent.setVisibility(View.VISIBLE)
        case None =>
          confirmRate.secondItem.setText(new String)
          confirmVSize.secondItem.setText(new String)
          confirmRate.parent.setVisibility(View.GONE)
          confirmVSize.parent.setVisibility(View.GONE)
      }
    }

    def renderDestinations(destinations: Seq[BaseActivity.AddressPresentation.ConfirmDestination]): Unit =
      me.renderDestinations(confirmDestinationCaption, confirmDestinationRows, destinations, BaseActivity.AddressPresentation.shouldShowPerDestinationAmounts(destinations))
  }

  class ChainEditView(val host: LinearLayout, manager: RateManager, fromWallet: ElectrumEclairWallet) extends HasHostView {
    val canSend: String = WalletApp.denom.parsedWithSign(fromWallet.info.lastBalance.toMilliSatoshi, cardIn, cardZero)
    val canSendFiat: String = WalletApp.currentMsatInFiatHuman(fromWallet.info.lastBalance.toMilliSatoshi)
    val inputChain: LinearLayout = host.findViewById(R.id.inputChain).asInstanceOf[LinearLayout]
    val fiatConverterBottomDivider: View = inputChain.findViewById(R.id.fiatConverterBottomDivider)
    if (fiatConverterBottomDivider != null) setVis(isVisible = false, fiatConverterBottomDivider)
    manager.hintFiatDenom setText getString(dialog_up_to).format(canSendFiat).html
    manager.hintDenom setText getString(dialog_up_to).format(canSend).html
  }

  class CircularSpinnerView(val host: View) extends HasHostView {
    val label: TextView = host.findViewById(R.id.progressBarLabel).asInstanceOf[TextView]
  }

  class ChainSendView(val fromWallet: ElectrumEclairWallet, badge: Option[String], visibilityRes: Int) { me =>
    val body: ScrollView = getLayoutInflater.inflate(R.layout.frag_input_on_chain, null).asInstanceOf[ScrollView]
    val manager: RateManager = new RateManager(body, badge, visibilityRes, LNParams.fiatRates.info.rates, WalletApp.fiatCode)
    val chainEditView = new ChainEditView(body.findViewById(R.id.editChain).asInstanceOf[LinearLayout], manager, fromWallet)
    lazy val chainSlideshowView = new ChainSlideshowView(body findViewById R.id.slideshowChain)
    lazy val circularSpinnerView = new CircularSpinnerView(body findViewById R.id.progressBar)
    lazy val chainConfirmView = new ChainConfirmView(body findViewById R.id.confirmChain)
    lazy val chainReaderView = new ChainReaderView(body findViewById R.id.readerChain)

    body post UITask {
      val layoutParams = new LinearLayout.LayoutParams(body.getWidth, body.getWidth)
      chainSlideshowView.qrSlideshow.setLayoutParams(layoutParams)
      chainReaderView.barcodeReader.setLayoutParams(layoutParams)
      circularSpinnerView.host.setLayoutParams(layoutParams)
    }

    lazy private val views = List(chainEditView, chainSlideshowView, circularSpinnerView, chainConfirmView, chainReaderView)
    var onSectionSwitched: HasHostView => Unit = _
    var onReviewInvalidated: () => Unit = () => ()
    def switchTo(visibleSection: HasHostView): Unit = {
      for (section <- views) setVis(isVisible = section == visibleSection, section.host)
      if (onSectionSwitched != null) onSectionSwitched(visibleSection)
    }
    def switchButtons(alert: AlertDialog, on: Boolean): Unit = setVisMany(on -> getPositiveButton(alert), on -> getNegativeButton(alert), on -> getNeutralButton(alert), true -> body)
    val onDismissListener: DialogInterface.OnDismissListener = new DialogInterface.OnDismissListener { override def onDismiss(dialog: DialogInterface): Unit = haltProcesses }

    def haltProcesses: Unit = {
      // Destroy all running processes to not left them hanging
      for (sub <- chainSlideshowView.subscription) sub.unsubscribe
      chainReaderView.stop
    }

    def switchToEdit(alert: AlertDialog): Unit = {
      onReviewInvalidated()
      switchButtons(alert, on = true)
      switchTo(chainEditView)
      haltProcesses
    }

    def switchToConfirm(alert: AlertDialog,
                        totalAmount: MilliSatoshi,
                        fee: MilliSatoshi,
                        destinations: Seq[BaseActivity.AddressPresentation.ConfirmDestination] = Nil,
                        policyMeta: Option[ConfirmPolicyMeta] = None): Unit = {
      chainConfirmView.chainButtonsView.chainCancelButton setOnClickListener onButtonTap(alert.dismiss)
      chainConfirmView.chainButtonsView.chainEditButton setOnClickListener onButtonTap(me switchToEdit alert)
      chainConfirmView.confirmAmount.secondItem setText WalletApp.denom.parsedWithSign(totalAmount, cardIn, cardZero).html
      chainConfirmView.confirmFee.secondItem setText WalletApp.denom.parsedWithSign(fee, cardIn, cardZero).html
      chainConfirmView.confirmFiat.secondItem setText WalletApp.currentMsatInFiatHuman(totalAmount).html
      chainConfirmView.renderPolicy(policyMeta)
      chainConfirmView.renderDestinations(destinations)
      switchButtons(alert, on = false)
      switchTo(chainConfirmView)
      haltProcesses
    }

    def switchToHardwareOutgoing(alert: AlertDialog, psbt: Psbt): Unit = {
      chainSlideshowView.chainButtonsView.chainNextButton setOnClickListener onButtonTap(me switchToHardwareIncoming alert)
      chainSlideshowView.chainButtonsView.chainEditButton setOnClickListener onButtonTap(me switchToEdit alert)
      chainSlideshowView.chainButtonsView.chainCancelButton setOnClickListener onButtonTap(alert.dismiss)
      chainSlideshowView.activate(psbt)
      switchButtons(alert, on = false)
      switchTo(chainSlideshowView)
      chainReaderView.stop
    }

    def switchToHardwareIncoming(alert: AlertDialog): Unit = {
      chainReaderView.chainButtonsView.chainCancelButton setOnClickListener onButtonTap(alert.dismiss)
      chainReaderView.chainButtonsView.chainEditButton setOnClickListener onButtonTap(me switchToEdit alert)
      chainReaderView.chainButtonsView.chainText setText dialog_hw_scan_signed
      setVis(isVisible = false, chainReaderView.chainButtonsView.chainNextButton)
      for (sub <- chainSlideshowView.subscription) sub.unsubscribe
      switchButtons(alert, on = false)
      switchTo(chainReaderView)
      chainReaderView.start
    }

    def switchToSpinner(alert: AlertDialog, labelText: String = null): Unit = {
      switchButtons(alert, on = false)
      val hasLabel = labelText != null && labelText.nonEmpty
      setVis(isVisible = hasLabel, circularSpinnerView.label)
      if (hasLabel) circularSpinnerView.label.setText(labelText)
      switchTo(circularSpinnerView)
      haltProcesses
    }
  }

  // Guards and send/receive helpers

  def lnSendGuard(prExt: PaymentRequestExt, container: View)(onOK: Option[MilliSatoshi] => Unit): Unit = LNParams.cm.checkIfSendable(prExt.pr.paymentHash) match {
    case _ if !LNParams.cm.all.values.exists(Channel.isOperationalOrWaiting) => snack(container, getString(error_ln_no_chans).html, dialog_ok, _.dismiss)
    case _ if !prExt.pr.features.hasFeature(Features.PaymentSecret) => snack(container, getString(error_ln_send_no_secret).html, dialog_ok, _.dismiss)
    case _ if !LNParams.cm.all.values.exists(Channel.isOperational) => snack(container, getString(error_ln_waiting).html, dialog_ok, _.dismiss)

    case _ if LNParams.cm.operationalCncs(LNParams.cm.all.values).maxBy(_.commits.availableForSend).commits.availableForSend < LNParams.minPayment =>
      snack(container, getString(error_ln_send_reserve).html, dialog_ok, _.dismiss)

    case _ if prExt.pr.amountOpt.exists(_ < LNParams.minPayment) =>
      val requestedHuman = WalletApp.denom.parsedWithSign(prExt.pr.amountOpt.get, cardIn, cardZero)
      val minHuman = WalletApp.denom.parsedWithSign(LNParams.minPayment, cardIn, cardZero)
      val msg = getString(error_ln_send_small).format(requestedHuman, minHuman).html
      snack(container, msg, dialog_ok, _.dismiss)

    case _ if prExt.hasSplitIssue => snack(container, getString(error_ln_send_split).html, dialog_ok, _.dismiss)
    case _ if prExt.pr.isExpired => snack(container, getString(error_ln_send_expired).html, dialog_ok, _.dismiss)
    case Some(PaymentInfo.NOT_SENDABLE_IN_FLIGHT) => snack(container, getString(error_ln_send_in_flight).html, dialog_ok, _.dismiss)
    case Some(PaymentInfo.NOT_SENDABLE_SUCCESS) => snack(container, getString(error_ln_send_done_already).html, dialog_ok, _.dismiss)
    case _ if prExt.pr.prefix != Bolt11Invoice.prefixes(LNParams.chainHash) => snack(container, getString(error_ln_send_network).html, dialog_ok, _.dismiss)
    case _ => onOK(prExt.pr.amountOpt)
  }

  def lnReceiveGuard(into: Iterable[Channel], container: View)(onOk: => Unit): Unit = LNParams.cm.sortedReceivable(into).lastOption match {
    case _ if !into.exists(Channel.isOperationalOrWaiting) => snack(container, getString(error_ln_no_chans).html, dialog_ok, _.dismiss)
    case _ if !into.exists(Channel.isOperational) => snack(container, getString(error_ln_waiting).html, dialog_ok, _.dismiss)
    case None => snack(container, getString(error_ln_receive_no_update).html, dialog_ok, _.dismiss)

    case Some(cnc) =>
      if (cnc.commits.availableForReceive < 0L.msat) {
        val reservePlusMinPayment = cnc.commits.availableForReceive + LNParams.minPayment
        val reserveHuman = WalletApp.denom.parsedWithSign(-reservePlusMinPayment, cardIn, cardZero)
        snack(container, getString(error_ln_receive_reserve).format(reserveHuman).html, dialog_ok, _.dismiss)
      } else onOk
  }

  abstract class OffChainSender(val maxSendable: MilliSatoshi, val minSendable: MilliSatoshi) extends HasTypicalChainFee {
    val body: android.view.ViewGroup = getLayoutInflater.inflate(R.layout.frag_input_off_chain, null).asInstanceOf[android.view.ViewGroup]
    lazy val manager = new RateManager(body, getString(dialog_set_label).asSome, dialog_visibility_private, LNParams.fiatRates.info.rates, WalletApp.fiatCode)
    val alert: AlertDialog

    val canSendFiatHuman: String = WalletApp.currentMsatInFiatHuman(maxSendable)
    val canSendHuman: String = WalletApp.denom.parsedWithSign(maxSendable, cardIn, cardZero)
    manager.hintFiatDenom.setText(getString(dialog_up_to).format(canSendFiatHuman).html)
    manager.hintDenom.setText(getString(dialog_up_to).format(canSendHuman).html)

    manager.inputAmount addTextChangedListener onTextChange { _ =>
      updatePopupButton(getNeutralButton(alert), isNeutralEnabled)
      updatePopupButton(getPositiveButton(alert), isPayEnabled)
    }

    def neutral(alert: AlertDialog): Unit
    def send(alert: AlertDialog): Unit
    def isNeutralEnabled: Boolean
    def isPayEnabled: Boolean

    def baseSendNow(prExt: PaymentRequestExt, alert: AlertDialog): Unit = {
      val cmd = LNParams.cm.makeSendCmd(prExt, LNParams.cm.all.values.toList, LNParams.cm.feeReserve(manager.resultMsat), manager.resultMsat).modify(_.split.totalSum).setTo(manager.resultMsat)
      val pd = PaymentDescription(split = None, label = manager.resultExtraInput, semanticOrder = None, invoiceText = prExt.descriptionOpt getOrElse new String)
      replaceOutgoingPayment(prExt, pd, action = None, sentAmount = cmd.split.myPart)
      LNParams.cm.localSend(cmd)
      alert.dismiss
    }

    def proceedSplit(prExt: PaymentRequestExt, origAmount: MilliSatoshi, alert: AlertDialog): Unit = {
      val cmd = LNParams.cm.makeSendCmd(prExt, LNParams.cm.all.values.toList, LNParams.cm.feeReserve(manager.resultMsat), manager.resultMsat).modify(_.split.totalSum).setTo(origAmount)
      val pd = PaymentDescription(cmd.split.asSome, label = manager.resultExtraInput, semanticOrder = None, invoiceText = prExt.descriptionOpt getOrElse new String)
      goToWithValue(value = SplitParams(prExt, action = None, pd, cmd, typicalChainTxFee), target = ClassNames.qrSplitActivityClass)
      alert.dismiss
    }
  }

  abstract class OffChainReceiver(into: Iterable[Channel], initMaxReceivable: MilliSatoshi, initMinReceivable: MilliSatoshi, privateNodeId: Boolean) {
    val body: ViewGroup = getLayoutInflater.inflate(R.layout.frag_input_off_chain, null).asInstanceOf[ViewGroup]
    val CommitsAndMax(cs, maxReceivable) = LNParams.cm.maxReceivable(LNParams.cm sortedReceivable into).get
    val manager: RateManager = getManager

    // It's important to cut down any msat leftover here, otherwise payment may become undeliverable
    val finalMaxReceivable: MilliSatoshi = initMaxReceivable.min(maxReceivable).truncateToSatoshi.toMilliSatoshi
    val finalMinReceivable: MilliSatoshi = initMinReceivable.min(finalMaxReceivable).max(LNParams.minPayment)
    val canReceiveHuman: String = WalletApp.denom.parsedWithSign(finalMaxReceivable, cardIn, cardZero)
    val canReceiveFiatHuman: String = WalletApp.currentMsatInFiatHuman(finalMaxReceivable)

    def receive(alert: AlertDialog): Unit = {
      val preimage: ByteVector32 = randomBytes32
      val description: PaymentDescription = getDescription
      val secret = randomBytes32
      val node_key = if (privateNodeId || cs.length > 1) LNParams.secret.keys.fakeInvoiceKey(secret) else LNParams.secret.keys.ourFakeNodeIdKey(cs.head.commits.remoteInfo.nodeId).privateKey
      val prExt = LNParams.cm.makePrExt(toReceive = manager.resultMsat, description, allowedChans = cs, Crypto.sha256(preimage), secret, node_key)
      LNParams.cm.payBag.replaceIncomingPayment(prExt, preimage, description, BaseActivity.totalBalance, LNParams.fiatRates.info.rates)
      WalletApp.app.showStickyNotification(incoming_notify_title, incoming_notify_body, manager.resultMsat)
      // This must be called AFTER PaymentInfo is present in db
      processInvoice(prExt)
      alert.dismiss
    }

    val alert: AlertDialog = {
      def setMax(alert1: AlertDialog): Unit = manager.updateText(finalMaxReceivable)
      val builder = titleBodyAsViewBuilder(getTitleText.asColoredView(R.color.cardLightning), manager.content)
      mkCheckFormNeutral(receive, none, setMax, builder, dialog_ok, dialog_cancel, dialog_max)
    }

    manager.inputAmount addTextChangedListener onTextChange { _ =>
      val withinBounds = finalMinReceivable <= manager.resultMsat && finalMaxReceivable >= manager.resultMsat
      updatePopupButton(button = getPositiveButton(alert), isEnabled = withinBounds)
    }

    manager.hintFiatDenom.setText(getString(dialog_up_to).format(canReceiveFiatHuman).html)
    manager.hintDenom.setText(getString(dialog_up_to).format(canReceiveHuman).html)
    updatePopupButton(getPositiveButton(alert), isEnabled = false)

    def getTitleText: String
    def getManager: RateManager
    def getDescription: PaymentDescription
    def processInvoice(prExt: PaymentRequestExt): Unit
  }
}

trait BaseCheckActivity extends BaseActivity { me =>
  def PROCEED(state: Bundle): Unit

  override def onResume: Unit = runAnd(super.onResume) {
    if (AppLock.isUnlockRequired(me) && WalletApp.useAuth) {
      val intent: Intent = new Intent(me, ClassNames.unlockActivityClass)
      startActivityForResult(intent, AppLock.REQUEST_CODE_UNLOCK)
    }
  }

  override def START(state: Bundle): Unit = {
    if (WalletApp.isAlive && LNParams.isOperational) PROCEED(state) else {
      // The way Android works is we can get some objects nullified when restoring from background
      // when that happens we make sure to free all remaining resources and start from scratch
      WalletApp.freePossiblyUsedRuntimeResouces
      me exitTo ClassNames.mainActivityClass
    }
  }
}

trait HasTypicalChainFee {
  lazy val typicalChainTxFee: MilliSatoshi = {
    val target = LNParams.feeRates.info.onChainFeeConf.feeTargets.mutualCloseBlockTarget
    val feerate = LNParams.feeRates.info.onChainFeeConf.feeEstimator.getFeeratePerKw(target)
    // Should not be used by long-lived instances since this info is getting outdated
    Transactions.weight2fee(feerate, weight = 750).toMilliSatoshi
  }

  def replaceOutgoingPayment(ext: PaymentRequestExt, description: PaymentDescription, action: Option[PaymentAction], sentAmount: MilliSatoshi, seenAt: Long = System.currentTimeMillis): Unit =
    LNParams.cm.payBag.replaceOutgoingPayment(ext, description, action, sentAmount, BaseActivity.totalBalance, LNParams.fiatRates.info.rates, typicalChainTxFee, seenAt)
}

trait ChanErrorHandlerActivity extends BaseCheckActivity { me =>
  // Activities extending from this trait process unknown channel errors by default, also can be configured to handle other types of channel-related exceptions
  val channelErrors: Cache[ByteVector32, JInt] = CacheBuilder.newBuilder.expireAfterAccess(30, TimeUnit.SECONDS).maximumSize(500).build[ByteVector32, JInt]
  val MAX_ERROR_COUNT_WITHIN_WINDOW = 4

  def chanUnknown(worker: CommsTower.Worker, reestablish: ChannelReestablish): Unit = UITask {
    val errorCount = Option(channelErrors getIfPresent reestablish.channelId).getOrElse(0: JInt)
    if (errorCount >= MAX_ERROR_COUNT_WITHIN_WINDOW) return

    def break(alert: AlertDialog): Unit = runAnd(alert.dismiss)(worker requestRemoteForceClose reestablish.channelId)
    val msg = getString(error_channel_unknown).format(reestablish.channelId.toHex, worker.info.nodeSpecificPubKey.toString, worker.info.nodeId.toString).html
    val builder = new AlertDialog.Builder(me).setCustomTitle(getString(error_channel).asDefView).setCancelable(true).setMessage(msg)
    mkCheckFormNeutral(_.dismiss, share(msg), break, builder, dialog_ok, dialog_share, dialog_break)
    channelErrors.put(reestablish.channelId, errorCount + 1)
  }.run

  def chanError(chanId: ByteVector32, msg: String, info: RemoteNodeInfo): Unit = UITask {
    val errorCount = Option(channelErrors getIfPresent chanId).getOrElse(default = 0: JInt)
    val builder = new AlertDialog.Builder(me).setCustomTitle(getString(error_channel).asDefView).setMessage(msg.html)
    if (errorCount < MAX_ERROR_COUNT_WITHIN_WINDOW) mkCheckForm(_.dismiss, share(msg), builder, dialog_ok, dialog_share)
    channelErrors.put(chanId, errorCount + 1)
  }.run
}

trait QRActivity extends BaseCheckActivity { me =>
  def shareData(bitmap: Bitmap, bech32: String): Unit = {
    val paymentRequestFilePath = new File(getCacheDir, "images")
    if (!paymentRequestFilePath.isFile) paymentRequestFilePath.mkdirs
    val out = new FileOutputStream(s"$paymentRequestFilePath/qr.png")
    bitmap.compress(Bitmap.CompressFormat.PNG, 85, out)
    out.close

    val savedFile = new File(paymentRequestFilePath, "qr.png")
    val fileURI = FileProvider.getUriForFile(me, getPackageName, savedFile)
    val share = new Intent setAction Intent.ACTION_SEND setType "text/plain" addFlags Intent.FLAG_GRANT_READ_URI_PERMISSION
    share.putExtra(Intent.EXTRA_TEXT, bech32).putExtra(Intent.EXTRA_STREAM, fileURI).setDataAndType(fileURI, getContentResolver getType fileURI)
    me startActivity Intent.createChooser(share, "Choose an app")
  }

  class QRViewHolder(itemView: View) extends RecyclerView.ViewHolder(itemView) {
    val qrCode: ImageView = itemView.findViewById(R.id.qrCode).asInstanceOf[ImageView]
    val qrLabel: TextView = itemView.findViewById(R.id.qrLabel).asInstanceOf[TextView]
    val qrShare: AppCompatButton = itemView.findViewById(R.id.qrShare).asInstanceOf[AppCompatButton]
    val qrEdit: AppCompatButton = itemView.findViewById(R.id.qrEdit).asInstanceOf[AppCompatButton]
    val qrCopy: AppCompatButton = itemView.findViewById(R.id.qrCopy).asInstanceOf[AppCompatButton]
  }
}

object QRActivity {
  val writer = new QRCodeWriter
  val hints = new java.util.Hashtable[EncodeHintType, Any]
  hints.put(EncodeHintType.ERROR_CORRECTION, ErrorCorrectionLevel.M)
  hints.put(EncodeHintType.MARGIN, 1)

  def get(data: String, size: Int): Bitmap = {
    val bitMatrix = writer.encode(data, BarcodeFormat.QR_CODE, size, size, hints)
    val (width, height) = (bitMatrix.getWidth, bitMatrix.getHeight)
    val pixels = new Array[Int](width * height)

    for {
      xPos <- 0 until width
      yPos <- 0 until height
      isBlack = bitMatrix.get(xPos, yPos)
      color = if (isBlack) Color.BLACK else Color.WHITE
    } pixels(yPos * width + xPos) = color

    val qrBitmap = Bitmap.createBitmap(width, height, ARGB_8888)
    qrBitmap.setPixels(pixels, 0, size, 0, 0, width, height)
    qrBitmap
  }
}

abstract class ChainWalletCards(host: BaseActivity) { self =>
  private var cardViews: List[ChainCard] = Nil

  def init(wallets: List[ElectrumEclairWallet] = Nil): Unit = {
    cardViews = List.fill(wallets.size)(new ChainCard)
    cardViews.map(_.view).foreach(holder.addView)
  }

  def update(wallets: List[ElectrumEclairWallet] = Nil): Unit = cardViews.zip(wallets).foreach {
    case (card, wallet) => card updateView wallet
  }

  def unPad(wallets: List[ElectrumEclairWallet] = Nil): Unit = cardViews.foreach(_.unPad)

  class ChainCard {
    val view: SwipeRevealLayout = host.getLayoutInflater.inflate(R.layout.frag_chain_card, null).asInstanceOf[SwipeRevealLayout]
    val chainPaddingWrap: LinearLayout = view.findViewById(R.id.chainPaddingWrap).asInstanceOf[LinearLayout]
    val chainWrap: CardView = view.findViewById(R.id.chainWrap).asInstanceOf[CardView]

    val chainContainer: View = view.findViewById(R.id.chainContainer).asInstanceOf[View]
    val coinControlOn: ImageView = view.findViewById(R.id.coinControlOn).asInstanceOf[ImageView]
    val setItemLabel: NoboButton = view.findViewById(R.id.setItemLabel).asInstanceOf[NoboButton]
    val coinControl: NoboButton = view.findViewById(R.id.coinControl).asInstanceOf[NoboButton]
    val removeItem: NoboButton = view.findViewById(R.id.removeItem).asInstanceOf[NoboButton]

    val chainLabel: TextView = view.findViewById(R.id.chainLabel).asInstanceOf[TextView]
    val chainWalletNotice: TextView = view.findViewById(R.id.chainWalletNotice).asInstanceOf[TextView]

    val chainBalanceWrap: LinearLayout = view.findViewById(R.id.chainBalanceWrap).asInstanceOf[LinearLayout]
    val chainBalanceFiat: TextView = view.findViewById(R.id.chainBalanceFiat).asInstanceOf[TextView]
    val chainBalance: TextView = view.findViewById(R.id.chainBalance).asInstanceOf[TextView]

    val receiveBitcoinTip: ImageView = view.findViewById(R.id.receiveBitcoinTip).asInstanceOf[ImageView]
    val showMenuTip: ImageView = view.findViewById(R.id.showMenuTip).asInstanceOf[ImageView]

    def unPad: Unit = {
      val padding: Int = chainPaddingWrap.getPaddingTop
      chainPaddingWrap.setPadding(padding, padding, padding, 0)
      view.setLockDrag(true)
    }

    def updateView(wallet: ElectrumEclairWallet): Unit = {
      chainBalance.setText(WalletApp.denom.parsedWithSign(wallet.info.balanceWithChange.toMilliSatoshi, cardIn, btcCardZero).html)
      chainBalanceFiat.setText(WalletApp currentMsatInFiatHuman wallet.info.balanceWithChange.toMilliSatoshi)

      val chainBalanceVisible = wallet.info.balanceWithChange > 0L.sat
      val plusTipVisible = (wallet.isBuiltIn || !wallet.isSigning) && !chainBalanceVisible
      val menuTipVisible = !(wallet.isBuiltIn || !wallet.isSigning) && !chainBalanceVisible

      host.setVisMany(chainBalanceVisible -> chainBalanceWrap, plusTipVisible -> receiveBitcoinTip, menuTipVisible -> showMenuTip)
      host.setVisMany(wallet.info.core.isRemovable -> setItemLabel, wallet.info.core.isRemovable -> removeItem, wallet.info.isCoinControlOn -> coinControlOn)

      host.chainWalletNotice(wallet) foreach { textRes =>
        host.setVis(isVisible = true, chainWalletNotice)
        chainWalletNotice.setText(textRes)
      }

      chainContainer.setBackgroundResource(host chainWalletBackground wallet)
      setItemLabel setOnClickListener host.onButtonTap(self onLabelTap wallet)
      coinControl setOnClickListener host.onButtonTap(self onCoinControlTap wallet)
      removeItem setOnClickListener host.onButtonTap(self onRemoveTap wallet)
      chainWrap setOnClickListener host.onButtonTap(self onWalletTap wallet)
      chainLabel setText wallet.info.label
    }
  }

  def onLabelTap(wallet: ElectrumEclairWallet): Unit
  def onRemoveTap(wallet: ElectrumEclairWallet): Unit
  def onCoinControlTap(wallet: ElectrumEclairWallet): Unit
  def onWalletTap(wallet: ElectrumEclairWallet): Unit
  def holder: LinearLayout
}
