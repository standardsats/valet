package finance.valet

import android.app.{Activity, PendingIntent}
import android.content.{DialogInterface, Intent}
import android.net.Uri
import android.os.{Build, Bundle}
import android.text.InputType
import android.view.inputmethod.EditorInfo
import android.view.{View, ViewGroup, WindowManager}
import android.widget.{ArrayAdapter, LinearLayout}
import androidx.appcompat.app.AlertDialog
import androidx.transition.TransitionManager
import finance.valet.BaseActivity.StringOps
import finance.valet.R.string._
import finance.valet.utils.LocalBackup
import com.google.common.io.ByteStreams
import com.ornach.nobobutton.NoboButton
import fr.acinq.bitcoin.MnemonicCode
import fr.acinq.eclair.wire.CommonCodecs.nodeaddress
import fr.acinq.eclair.wire.{Domain, NodeAddress}
import immortan.crypto.Tools.{SEPARATOR, none, runAnd, ~}
import immortan.crypto.ChannelBackup
import immortan.wire.ExtCodecs
import immortan.{LNParams, LightningNodeKeys, WalletSecret}
import scodec.bits.{BitVector, ByteVector}

import scala.collection.JavaConverters._
import scala.util.{Failure, Success, Try}


object SetupActivity {
  def fromMnemonics(mnemonics: List[String], host: BaseActivity): Unit = {
    val walletSeed = MnemonicCode.toSeed(mnemonics, passphrase = new String)
    val keys = LightningNodeKeys.makeFromSeed(seed = walletSeed.toArray)
    val secret = WalletSecret(keys, mnemonics, walletSeed)

    try {
      // Implant graph into db file from resources
      val snapshotName = LocalBackup.getGraphResourceName(LNParams.chainHash)
      val compressedPlainBytes = ByteStreams.toByteArray(host.getAssets open snapshotName)
      val plainBytes = ExtCodecs.compressedByteVecCodec.decode(BitVector view compressedPlainBytes)
      LocalBackup.copyPlainDataToDbLocation(host, WalletApp.dbFileNameGraph, plainBytes.require.value)
    } catch {
      case e: Throwable => println(s"Failed to read compressed graph due: $e")
    }

    WalletApp.extDataBag.putSecret(secret)
    WalletApp.makeOperational(secret)
  }
}

class SetupActivity extends BaseActivity { me =>
  private[this] lazy val activitySetupMain = findViewById(R.id.activitySetupMain).asInstanceOf[LinearLayout]
  private[this] lazy val networkSetup = findViewById(R.id.networkSetup).asInstanceOf[LinearLayout]
  private[this] lazy val restoreOptionsButton = findViewById(R.id.restoreOptionsButton).asInstanceOf[NoboButton]
  private[this] lazy val restoreOptions = findViewById(R.id.restoreOptions).asInstanceOf[LinearLayout]
  private[this] final val FILE_REQUEST_CODE = 112
  private[this] final val PENDING_ITEM_REQUEST_CODE = 113
  private[this] final val PENDING_ITEM_URI = "pendingItemUri"
  private[this] var pendingItemUri = Option.empty[Uri]

  lazy private[this] val enforceTor = new SettingsHolder(me) {
    override def updateView: Unit = settingsCheck.setChecked(WalletApp.ensureTor)
    settingsTitle.setText(settings_ensure_tor)
    setVis(isVisible = false, settingsInfo)
    disableIfOldAndroid

    view setOnClickListener onButtonTap {
      putBoolAndUpdateView(WalletApp.ENSURE_TOR, !WalletApp.ensureTor)
    }
  }

  lazy private[this] val electrum: SettingsHolder = new SettingsHolder(me) {
    setVis(isVisible = false, settingsCheck)

    override def updateView: Unit = WalletApp.customElectrumAddress match {
      case Success(nodeAddress) => setTexts(settings_custom_electrum_enabled, nodeAddress.toString)
      case _ => setTexts(settings_custom_electrum_disabled, me getString settings_custom_electrum_disabled_tip)
    }

    view setOnClickListener onButtonTap {
      val (container, extraInputLayout, extraInput) = singleInputPopup
      val builder = titleBodyAsViewBuilder(getString(settings_custom_electrum_disabled).asDefView, container)
      mkCheckForm(alert => runAnd(alert.dismiss)(proceed), none, builder, dialog_ok, dialog_cancel)
      extraInputLayout.setHint(settings_custom_electrum_host_port)
      showKeys(extraInput)

      def proceed: Unit = {
        val input = extraInput.getText.toString.trim
        def saveAddress(address: String) = WalletApp.app.prefs.edit.putString(WalletApp.CUSTOM_ELECTRUM_ADDRESS, address)
        // Unlike the same setting in SettingsActivity there is no restart notice here: the
        // address is read by WalletApp.makeOperational, which only runs once setup finishes,
        // so a node chosen now is already in place for the very first connection.
        if (input.nonEmpty) runInFutureProcessOnUI(saveUnsafeElectrumAddress, onFail)(_ => updateView)
        else runAnd(saveAddress(new String).commit)(updateView)

        def saveUnsafeElectrumAddress: Unit = {
          val idx = input.lastIndexOf(':')
          require(idx > 0 && idx < input.length - 1, "Expected <host>:<port>")
          val hostOrIP ~ port = input.splitAt(idx)
          val nodeAddress = NodeAddress.fromParts(hostOrIP, port.tail.toInt, Domain)
          saveAddress(nodeaddress.encode(nodeAddress).require.toHex).commit
        }
      }
    }

    def setTexts(titleRes: Int, info: String): Unit = {
      settingsTitle.setText(titleRes)
      settingsInfo.setText(info)
    }
  }

  // Only our own uri is taken from a saved state. An open scanner sheet is saved there, too, but it has no empty constructor and trying to restore it is a crash.
  override def onCreate(savedActivityState: Bundle): Unit = {
    pendingItemUri = Option(savedActivityState).flatMap(state => Option(state getString PENDING_ITEM_URI)).map(Uri.parse)
    super.onCreate(null)
  }

  override def START(s: Bundle): Unit = {
    setContentView(R.layout.activity_setup)
    networkSetup.addView(enforceTor.view)
    networkSetup.addView(electrum.view)
    enforceTor.updateView
    electrum.updateView
  }

  override def onSaveInstanceState(outState: Bundle): Unit = {
    super.onSaveInstanceState(outState)
    pendingItemUri.foreach(uri => outState.putString(PENDING_ITEM_URI, uri.toString))
  }

  private[this] lazy val englishWordList = {
    val rawData = getAssets.open("bip39_english_wordlist.txt")
    scala.io.Source.fromInputStream(rawData, "UTF-8").getLines.toArray
  }

  var proceedWithMnemonics: List[String] => Unit = mnemonics => {
    // Make sure this method can be run at most once (to not set runtime data twice) by replacing it with a noop method right away
    runInFutureProcessOnUI(SetupActivity.fromMnemonics(mnemonics, me), onFail)(_ => me exitTo ClassNames.hubActivityClass)
    TransitionManager.beginDelayedTransition(activitySetupMain)
    activitySetupMain.setVisibility(View.GONE)
    proceedWithMnemonics = none
  }

  // User has just provided a phrase, so there is no need to check if it was written down
  private def restoreWithMnemonics(mnemonics: List[String]): Unit = {
    WalletApp.app.prefs.edit.putBoolean(WalletApp.SEED_BACKUP_CONFIRMED, true).commit
    proceedWithMnemonics(mnemonics)
  }

  override def onActivityResult(requestCode: Int, resultCode: Int, resultData: Intent): Unit =
    if (requestCode == FILE_REQUEST_CODE && resultCode == Activity.RESULT_OK && resultData != null) {
      restoreFromBackupUri(resultData.getData, canAskAccess = true)
    } else if (requestCode == PENDING_ITEM_REQUEST_CODE) {
      val grantedUri = pendingItemUri
      pendingItemUri = None

      if (resultCode == Activity.RESULT_OK) grantedUri.foreach { mediaUri =>
        Try(LocalBackup.clearPendingFlag(me, mediaUri)) match {
          case Success(_) => restoreFromBackupUri(mediaUri, canAskAccess = false)
          case Failure(exception) => onReadFail(exception)
        }
      }
    }

  private def onReadFail(error: Throwable): Unit =
    onFail(getString(R.string.error_could_not_read_backup) format WalletApp.app.userFacingError(error))

  // Access is asked once: if a granted item still can not be read, asking again would only show the same dialog
  private def restoreFromBackupUri(uri: Uri, canAskAccess: Boolean): Unit =
    Try(LocalBackup.readAllBytes(me, uri)) match {
      case Success(cipherBytes) => askMnemonicsAndRestore(cipherBytes)
      case Failure(exception) =>
        val access = if (!canAskAccess) None else for {
          mediaUri <- LocalBackup.pendingItemUri(me, uri, exception)
          request <- LocalBackup.pendingAccessRequest(me, mediaUri)
        } yield (mediaUri, request)

        access.fold(onReadFail(exception)) { case (mediaUri, request) => askPendingItemAccess(mediaUri, request) }
    }

  // A backup left pending by an older app version can not be opened until the user gives access to it
  private def askPendingItemAccess(mediaUri: Uri, request: PendingIntent): Unit = {
    val builder = new AlertDialog.Builder(me).setMessage(getString(R.string.error_backup_pending).html)
    mkCheckForm(alert => runAnd(alert.dismiss)(askAccess), none, builder, dialog_ok, dialog_cancel)

    def askAccess: Unit = {
      pendingItemUri = Some(mediaUri)
      Try(startIntentSenderForResult(request.getIntentSender, PENDING_ITEM_REQUEST_CODE, null, 0, 0, 0)).failed.foreach(onReadFail)
    }
  }

  private def askMnemonicsAndRestore(cipherBytes: Array[Byte]): Unit =
    showMnemonicPopup(R.string.action_backup_present_title) { mnemonics =>
      val walletSeed = MnemonicCode.toSeed(mnemonics, passphrase = new String)
      ChannelBackup.decrypt(ByteVector.view(cipherBytes), walletSeed) match {

        case Success(backup) =>
          def restore(signetId: Option[String]): Unit = {
            LocalBackup.copyPlainDataToDbLocation(me, WalletApp.dbFileNameEssential, backup.database)
            signetId.foreach { id =>
              WalletApp.restoreSignetSettings(id)
              // The restored channels already belong to this chain; establish their identity before startup's switch guard.
              WalletApp.app.prefs.edit.putString(WalletApp.SIGNET_CHAIN_DATA, id).commit
            }
            WalletApp.backupSaveWorker.replaceWork(true)
            restoreWithMnemonics(mnemonics)
          }

          backup.signetId match {
            case Some(_) if !WalletApp.isSignetFlavor => onFail(getString(error_backup_signet_network))
            case Some(id) if id == WalletApp.MUTINYNET_ID || (id.startsWith(WalletApp.CUSTOM_SIGNET_ID_PREFIX) && WalletApp.electrumAddress(id.drop(WalletApp.CUSTOM_SIGNET_ID_PREFIX.length)).isSuccess) => restore(Some(id))
            case Some(_) => onFail(getString(error_backup_signet_network))
            case None if WalletApp.isSignetFlavor => chooseBackupSignet(id => restore(Some(id)))
            case None => restore(None)
          }

        case Failure(exception) =>
          val msg = getString(R.string.error_could_not_decrypt)
          onFail(msg format WalletApp.app.userFacingError(exception))
      }
    }

  // Old backups have no chain identity. Ask before importing any channel records or starting network connections.
  private def chooseBackupSignet(restore: String => Unit): Unit = {
    new AlertDialog.Builder(me).setTitle(restore_signet_network)
      .setItems(Array[CharSequence]("Mutinynet", getString(settings_custom_signet)), new DialogInterface.OnClickListener {
        override def onClick(dialog: DialogInterface, which: Int): Unit = if (which == 0) restore(WalletApp.MUTINYNET_ID) else {
          val (container, inputLayout, input) = singleInputPopup
          inputLayout.setHint(settings_custom_electrum_host_port)
          val builder = titleBodyAsViewBuilder(getString(settings_custom_signet).asDefView, container)
          mkCheckForm(alert => {
            val address = input.getText.toString.trim
            def encode: String = {
              val idx = address.lastIndexOf(':')
              require(idx > 0 && idx < address.length - 1, "Expected <host>:<port>")
              val node = NodeAddress.fromParts(address.take(idx), address.drop(idx + 1).toInt, Domain)
              WalletApp.CUSTOM_SIGNET_ID_PREFIX + nodeaddress.encode(node).require.toHex
            }
            runInFutureProcessOnUI(encode, onFail)(id => runAnd(alert.dismiss)(restore(id)))
          }, none, builder, dialog_ok, dialog_cancel)
          showKeys(input)
        }
      }).show
  }

  def createNewWallet(view: View): Unit = {
    val twelveWordsEntropy: ByteVector = fr.acinq.eclair.randomBytes(16)
    val mnemonic = MnemonicCode.toMnemonics(twelveWordsEntropy, englishWordList)
    // Could be left from a restore which has failed
    WalletApp.app.prefs.edit.remove(WalletApp.SEED_BACKUP_CONFIRMED).commit
    proceedWithMnemonics(mnemonic)
  }

  def showRestoreOptions(view: View): Unit = {
    TransitionManager.beginDelayedTransition(activitySetupMain)
    restoreOptionsButton.setVisibility(View.GONE)
    restoreOptions.setVisibility(View.VISIBLE)
  }

  def useBackupFile(view: View): Unit = LocalBackup.openPicker(me, new Intent(Intent.ACTION_OPEN_DOCUMENT).setType("*/*"), FILE_REQUEST_CODE)

  def useRecoveryPhrase(view: View): Unit = showMnemonicPopup(R.string.action_recovery_phrase_title)(restoreWithMnemonics)

  // Suggested words are shown in a window of its own which does not get flags of a dialog, so a screen recording would have what is typed.
  // A list asks for its first view before that window is there, and gets attached to it before anything is drawn.
  private class SecureWordAdapter extends ArrayAdapter[String](me, android.R.layout.simple_list_item_1, englishWordList) {
    private[this] var securedList: ViewGroup = _

    override def getView(position: Int, convertView: View, parent: ViewGroup): View = {
      if (parent != securedList) {
        securedList = parent
        if (parent.isAttachedToWindow) secureWindow(parent)
        parent addOnAttachStateChangeListener new View.OnAttachStateChangeListener {
          override def onViewAttachedToWindow(list: View): Unit = secureWindow(list)
          override def onViewDetachedFromWindow(list: View): Unit = none
        }
      }

      super.getView(position, convertView, parent)
    }

    private def secureWindow(list: View): Unit = list.getRootView.getLayoutParams match {
      case params: WindowManager.LayoutParams =>
        params.flags |= WindowManager.LayoutParams.FLAG_SECURE
        getWindowManager.updateViewLayout(list.getRootView, params)
      case _ =>
    }
  }

  def showMnemonicPopup(title: Int)(onMnemonic: List[String] => Unit): Unit = {
    val mnemonicWrap = getLayoutInflater.inflate(R.layout.frag_mnemonic, null).asInstanceOf[LinearLayout]
    val recoveryPhrase = mnemonicWrap.findViewById(R.id.recoveryPhrase).asInstanceOf[com.hootsuite.nachos.NachoTextView]
    recoveryPhrase.addChipTerminator(' ', com.hootsuite.nachos.terminator.ChipTerminatorHandler.BEHAVIOR_CHIPIFY_TO_TERMINATOR)
    recoveryPhrase.addChipTerminator(',', com.hootsuite.nachos.terminator.ChipTerminatorHandler.BEHAVIOR_CHIPIFY_TO_TERMINATOR)
    recoveryPhrase.addChipTerminator('\n', com.hootsuite.nachos.terminator.ChipTerminatorHandler.BEHAVIOR_CHIPIFY_TO_TERMINATOR)
    recoveryPhrase setAdapter new SecureWordAdapter
    // Same reasons as in makeSensitive, but a single line password field from there can not have chips
    recoveryPhrase.setRawInputType(recoveryPhrase.getInputType | InputType.TYPE_TEXT_FLAG_NO_SUGGESTIONS)
    recoveryPhrase.setImeOptions(recoveryPhrase.getImeOptions | EditorInfo.IME_FLAG_NO_PERSONALIZED_LEARNING)
    if (Build.VERSION.SDK_INT >= Build.VERSION_CODES.O) recoveryPhrase.setImportantForAutofill(View.IMPORTANT_FOR_AUTOFILL_NO)

    def getMnemonicList: List[String] = {
      val mnemonic = recoveryPhrase.getText.toString.toLowerCase.trim
      val pureMnemonic = mnemonic.replaceAll("[^a-zA-Z0-9']+", SEPARATOR)
      pureMnemonic.split(SEPARATOR).toList
    }

    def proceed(alert: AlertDialog): Unit = try {
      MnemonicCode.validate(getMnemonicList, englishWordList)
      onMnemonic(getMnemonicList)
      alert.dismiss
    } catch {
      case exception: Throwable =>
        val msg = getString(R.string.error_wrong_phrase)
        onFail(msg format WalletApp.app.userFacingError(exception))
    }

    // Scanned words are only filled in: a compact SeedQR has no checksum, so user has to look at them before tapping OK
    def scanSeedQr: Unit = callScanner(new sheets.SeedQrBottomSheet(me, englishWordList, words => recoveryPhrase.setText(words.asJava)))

    val builder = titleBodyAsViewBuilder(getString(title).asDefView, mnemonicWrap)
    // Buttons are a part of a body here, same as when a transaction is confirmed
    val alert = mkCheckForm(none, none, builder, okRes = -1, noRes = -1, hasSecrets = true)
    val buttonsView = new ChainButtonsView(mnemonicWrap)

    buttonsView.chainEditButton setDrawableResource R.drawable.outline_qr_code_scanner_20_24
    buttonsView.chainEditButton setContentDescription getString(R.string.action_scan_seedqr)
    buttonsView.chainEditButton setOnClickListener onButtonTap(scanSeedQr)
    buttonsView.chainCancelButton setOnClickListener onButtonTap(alert.dismiss)
    buttonsView.chainNextButton setOnClickListener onButtonTap(proceed(alert))
    buttonsView.chainNextButton setEnabled false

    recoveryPhrase addTextChangedListener onTextChange { _ =>
      buttonsView.chainNextButton setEnabled getMnemonicList.size > 11
    }
  }
}
