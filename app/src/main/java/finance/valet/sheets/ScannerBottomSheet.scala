package finance.valet.sheets

import java.nio.charset.StandardCharsets
import java.nio.{ByteBuffer, ByteOrder}
import android.os.Bundle
import android.view.{LayoutInflater, View, ViewGroup, WindowManager}
import android.widget.{ImageButton, TextView}
import androidx.appcompat.view.ContextThemeWrapper
import finance.valet.{BaseActivity, WalletApp}
import finance.valet.BaseActivity
import finance.valet.R
import finance.valet.utils.SeedQr
import com.google.android.material.bottomsheet.BottomSheetDialogFragment
import com.google.zxing.{BarcodeFormat, DecodeHintType}
import com.journeyapps.barcodescanner.{BarcodeCallback, BarcodeResult, BarcodeView, CameraPreview, DefaultDecoderFactory}
import com.journeyapps.barcodescanner.camera.CameraSettings
import com.sparrowwallet.hummingbird.registry.{CryptoAccount, CryptoHDKey}
import com.sparrowwallet.hummingbird.{ResultType, UR, URDecoder}
import fr.acinq.bitcoin.DeterministicWallet._
import fr.acinq.bitcoin.{ByteVector32, Protocol}
import immortan.crypto.Tools._
import immortan.utils.ImplicitJsonFormats._
import immortan.utils.InputParser
import scodec.bits.ByteVector
import spray.json._

import scala.collection.JavaConverters._
import scala.language.implicitConversions
import scala.util.{Failure, Success, Try}


trait HasBarcodeReader extends BarcodeCallback {
  var lastAttempt: Long = 0L
  var barcodeReader: BarcodeView = _
  var instruction: TextView = _
}

trait HasUrDecoder extends HasBarcodeReader {
  val decoder: URDecoder = new URDecoder
  def onError(error: String)
  def onUR(ur: UR): Unit

  def handleUR(part: String): Unit = {
    val partAdded = Try(decoder receivePart part).getOrElse(false)
    if (!partAdded && System.currentTimeMillis - lastAttempt > 2000) {
      WalletApp.app.quickToast(R.string.error_nothing_useful)
      lastAttempt = System.currentTimeMillis
    }

    val pct = decoder.getEstimatedPercentComplete
    val pctAsFractionOf100 = (pct * 100).floor.toLong
    if (pct > 0D) instruction.setText(s"$pctAsFractionOf100%")

    for {
      result <- Option(decoder.getResult)
      isOK = result.resultType == ResultType.SUCCESS
    } if (isOK) onUR(result.ur) else onError(result.error)
  }
}

abstract class ScannerBottomSheet(host: BaseActivity) extends BottomSheetDialogFragment with HasBarcodeReader {
  private val noQrHint = new Runnable {
    override def run: Unit = if (isAdded) WalletApp.app.quickToast(R.string.error_scan_no_qr)
  }

  def resumeBarcodeReader: Unit = Option(barcodeReader).foreach { reader =>
    reader.removeCallbacks(noQrHint)
    reader.decodeContinuous(this)
    reader.resume
    reader.postDelayed(noQrHint, 8000L)
  }

  def pauseBarcodeReader: Unit = Option(barcodeReader).foreach { reader =>
    reader.removeCallbacks(noQrHint)
    setTorch(on = false)
    reader.pause
  }

  def cancelNoQrHint: Unit = Option(barcodeReader).foreach(_.removeCallbacks(noQrHint))

  override def onDestroyView: Unit = {
    pauseBarcodeReader
    Option(barcodeReader).foreach(_.stopDecoding)
    barcodeReader = null
    flashlight = null
    instruction = null
    super.onDestroyView
  }

  override def onResume: Unit = {
    super.onResume
    resumeBarcodeReader
  }

  override def onStop: Unit = {
    pauseBarcodeReader
    super.onStop
  }

  var flashlight: ImageButton = _

  override def onCreateView(inflater: LayoutInflater, container: ViewGroup, state: Bundle): View = {
    val contextThemeWrapper = new ContextThemeWrapper(host, R.style.AppTheme)
    val inflatorExt = inflater.cloneInContext(contextThemeWrapper)
    inflatorExt.inflate(R.layout.sheet_scanner, container, false)
  }

  override def onViewCreated(view: View, savedState: Bundle): Unit = {
    instruction = view.findViewById(R.id.instruction).asInstanceOf[TextView]
    barcodeReader = view.findViewById(R.id.reader).asInstanceOf[BarcodeView]
    flashlight = view.findViewById(R.id.flashlight).asInstanceOf[ImageButton]
    flashlight setOnClickListener host.onButtonTap(toggleTorch)

    val decodeHints = new java.util.HashMap[DecodeHintType, AnyRef]
    decodeHints.put(DecodeHintType.TRY_HARDER, java.lang.Boolean.TRUE)
    barcodeReader.setDecoderFactory(new DefaultDecoderFactory(
      java.util.Collections.singletonList[BarcodeFormat](BarcodeFormat.QR_CODE), decodeHints, null, 0))
    barcodeReader.setMarginFraction(0.05d)

    val cameraSettings: CameraSettings = barcodeReader.getCameraSettings
    cameraSettings.setAutoFocusEnabled(true)
    cameraSettings.setContinuousFocusEnabled(true)
    cameraSettings.setMeteringEnabled(true)
    cameraSettings.setBarcodeSceneModeEnabled(true)
    barcodeReader.setCameraSettings(cameraSettings)

    barcodeReader.addStateListener(new CameraPreview.StateListener {
      override def previewSized(): Unit = none
      override def previewStarted(): Unit = none
      override def previewStopped(): Unit = none
      override def cameraError(error: Exception): Unit = onCameraError
      override def cameraClosed(): Unit = none
    })

    val readerFrame = view.findViewById(R.id.readerFrame).asInstanceOf[View]
    readerFrame.post(new Runnable { override def run: Unit = resizeReaderFrame(readerFrame) })
  }

  private def resizeReaderFrame(readerFrame: View): Unit = {
    val metrics = host.getResources.getDisplayMetrics
    val density = metrics.density
    val width = readerFrame.getWidth
    if (width > 0) {
      val sideMargin = (24D * density).toInt
      val availableWidth = Math.max(1, width - sideMargin)
      val availableHeight = Math.max(1, (metrics.heightPixels * 0.7D).toInt)
      val layoutParams = readerFrame.getLayoutParams
      layoutParams.height = Math.min(availableWidth, availableHeight)
      readerFrame.setLayoutParams(layoutParams)
    }
  }

  def onCameraError: Unit = {
    cancelNoQrHint
    WalletApp.app.quickToast(R.string.error_camera_unavailable)
    try {
      if (isAdded) dismiss
    } catch none
  }

  private def setTorch(on: Boolean): Unit = {
    val icon = if (on) R.drawable.flashlight_on else R.drawable.flashlight_off
    flashlight.setImageResource(icon)
    flashlight.setTag(icon)
    barcodeReader.setTorch(on)
  }

  def toggleTorch: Unit = setTorch(on = flashlight.getTag != R.drawable.flashlight_on)
}

class OnceBottomSheet(host: BaseActivity, instructionOpt: Option[String], onScan: Runnable) extends ScannerBottomSheet(host) {
  def failedScan(error: Throwable): Unit = WalletApp.app.quickToast(error)
  def successfulScan(result: Any): Unit = runAnd(dismiss)(onScan.run)

  override def onViewCreated(view: View, savedState: Bundle): Unit = {
    super.onViewCreated(view, savedState)

    instructionOpt foreach { instructionText =>
      host.setVis(isVisible = true, instruction)
      instruction.setText(instructionText)
    }
  }

  override def barcodeResult(scanningResult: BarcodeResult): Unit = {
    val now = System.currentTimeMillis
    for {
      text <- Option(scanningResult.getText).map(_.trim).filter(_.nonEmpty) if now - lastAttempt > 2000
    } {
      cancelNoQrHint
      lastAttempt = now
      host.runInFutureProcessOnUI(InputParser.recordValue(text), failedScan)(successfulScan)
    }
  }
}

// Seed must not get into InputParser, which keeps the last scanned value, so this one does its own decoding
class SeedQrBottomSheet(host: BaseActivity, wordList: Seq[String], onPhrase: List[String] => Unit) extends ScannerBottomSheet(host) {
  override def onViewCreated(view: View, savedState: Bundle): Unit = {
    super.onViewCreated(view, savedState)
    // Camera preview shows the whole seed
    getDialog.getWindow.addFlags(WindowManager.LayoutParams.FLAG_SECURE)
    host.setVis(isVisible = true, instruction)
    instruction.setText(R.string.scan_seedqr_tip)
  }

  override def barcodeResult(scanningResult: BarcodeResult): Unit = {
    cancelNoQrHint

    SeedQr.decode(scanningResult.getResult, wordList) match {
      case Left(SeedQr.UnsupportedLength) => failedScan(R.string.error_seedqr_length)
      case Left(SeedQr.Invalid) => failedScan(R.string.error_seedqr_invalid)

      case Right(words) =>
        // No more results are delivered after this, so a phrase is provided at most once
        barcodeReader.stopDecoding
        // A frame which was being decoded when user has left the app gets here after its state is saved, a plain dismiss would throw then
        dismissAllowingStateLoss
        onPhrase(words)
    }
  }

  private def failedScan(errorRes: Int): Unit = {
    val now = System.currentTimeMillis
    if (now - lastAttempt > 2000) {
      WalletApp.app.quickToast(errorRes)
      lastAttempt = now
    }
  }
}

trait PairingData {
  val bip84FullPathPrefix = KeyPath(hardened(84L) :: hardened(0L) :: hardened(0L) :: Nil)
  val bip84PathPrefix = KeyPath(hardened(84L) :: hardened(0L) :: Nil)
  val masterFingerprint: Option[Long] = None
  val bip84XPub: ExtendedPublicKey
}

case class ZPubPairingData(zPubText: String) extends PairingData {
  val (_, bip84XPub) = ExtendedPublicKey.decode(zPubText, bip84PathPrefix)
}

case class HWBytesPairingData(urBytes: Bytes) extends PairingData {
  val charBuffer: JsObject = StandardCharsets.UTF_8.newDecoder.decode(ByteBuffer wrap urBytes).toString.parseJson.asJsObject
  val (_, bip84XPub) = ExtendedPublicKey.decode(json2String(charBuffer.fields("bip84").asJsObject fields "xpub"), bip84PathPrefix)
  val (_, masterXPub) = ExtendedPublicKey.decode(json2String(charBuffer fields "xpub"), KeyPath.Root)
  override val masterFingerprint: Option[Long] = fingerprint(masterXPub).asSome
}

case class HWAccountPairingData(urAccount: CryptoAccount) extends PairingData {
  private implicit def bytesToByteVector(bytes: Bytes): ByteVector = ByteVector.view(bytes)
  private implicit def arrayToLongFingerprint(fingerPrint: Bytes): Long = Protocol.uint32(urAccount.getMasterFingerprint, ByteOrder.BIG_ENDIAN)
  private def isBip84AccountKey(key: CryptoHDKey): Boolean = null != key && null != key.getOrigin && !key.isPrivateKey && KeyPath(key.getOrigin.getPath) == bip84FullPathPrefix
  override val masterFingerprint: Option[Long] = Some(urAccount.getMasterFingerprint)

  val bip84XPub: ExtendedPublicKey = urAccount.getOutputDescriptors.asScala.map(_.getHdKey).filter(isBip84AccountKey).map { hdKey =>
    ExtendedPublicKey(hdKey.getKey, ByteVector32(hdKey.getChainCode), hdKey.getOrigin.getDepth, KeyPath(hdKey.getOrigin.getPath), hdKey.getParentFingerprint)
  }.head
}

class URBottomSheet(host: BaseActivity, onPairData: PairingData => Unit) extends ScannerBottomSheet(host) with HasUrDecoder {
  override def barcodeResult(res: BarcodeResult): Unit = {
    cancelNoQrHint
    if (res.getText.toLowerCase startsWith "zpub") onZPub(res.getText) else handleUR(res.getText)
  }
  override def onError(error: String): Unit = host.onFail(error)

  override def onViewCreated(view: View, savedState: Bundle): Unit = {
    super.onViewCreated(view, savedState)

    val tip = host.getString(R.string.settings_hw_zpub_tip)
    host.setVis(isVisible = true, instruction)
    instruction.setText(tip)
  }

  def onZPub(zPubText: String): Unit = {
    scala.util.Try(ZPubPairingData apply zPubText) match {
      case Failure(why) => host.onFail(why)
      case Success(data) => onPairData(data)
    }

    dismiss
  }

  override def onUR(ur: UR): Unit = {
    scala.util.Try(ur.decodeFromRegistry) map {
      case urBytes: Bytes => HWBytesPairingData(urBytes)
      case urAccount: CryptoAccount => HWAccountPairingData(urAccount)
      case _ => throw new RuntimeException(host getString R.string.error_nothing_useful)
    } match {
      case Failure(why) => host.onFail(why)
      case Success(data) => onPairData(data)
    }

    dismiss
  }
}
