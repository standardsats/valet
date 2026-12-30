package finance.valet

import java.net.InetSocketAddress
import java.text.{DecimalFormat, SimpleDateFormat}
import java.util.Date
import akka.actor.Props
import android.net.Uri
import android.app.{Application, NotificationChannel, NotificationManager}
import android.content._
import android.os.{Build, VibrationEffect}
import android.text.format.DateFormat
import android.view.inputmethod.InputMethodManager
import android.widget.{EditText, Toast}
import androidx.appcompat.app.AppCompatDelegate
import androidx.multidex.MultiDex
import BaseActivity.StringOps
import finance.valet.utils.{AwaitService, LocalBackup}
import finance.valet.sqlite.DBInterfaceSQLiteAndroidMisc
import finance.valet.utils.DelayedNotification
import finance.valet.R.string._
import finance.valet.sqlite._
import com.guardanis.applock.AppLock
import com.softwaremill.quicklens._
import fr.acinq.bitcoin.{Block, ByteVector32, Satoshi, SatoshiLong, Transaction}
import fr.acinq.eclair._
import fr.acinq.eclair.blockchain.electrum.ElectrumClient.SSL
import fr.acinq.eclair.blockchain.electrum.ElectrumClientPool.ElectrumServerAddress
import fr.acinq.eclair.blockchain.electrum.ElectrumWallet.{TransactionReceived, TransactionRejected, WalletReady}
import fr.acinq.eclair.blockchain.electrum._
import fr.acinq.eclair.blockchain.electrum.db.{CompleteChainWalletInfo, SigningWallet, WatchingWallet}
import fr.acinq.eclair.blockchain.{CurrentBlockCount, EclairWallet}
import fr.acinq.eclair.channel.{CMD_CHECK_FEERATE, NormalCommits, PersistentChannelData}
import fr.acinq.eclair.router.Router.RouterConf
import fr.acinq.eclair.wire.CommonCodecs.nodeaddress
import fr.acinq.eclair.wire.NodeAddress
import immortan._
import immortan.crypto.Tools._
import immortan.sqlite._
import immortan.utils._
import rx.lang.scala.Observable
import scodec.bits.BitVector

import scala.collection.JavaConverters._
import scala.collection.mutable
import scala.concurrent.duration._
import scala.util.Try


object WalletApp {
  var chainWalletBag: SQLiteChainWallet = _
  var extDataBag: SQLiteDataExtended = _
  var lnUrlPayBag: SQLiteLNUrlPay = _
  var txDataBag: SQLiteTx = _
  var app: WalletApp = _

  val txDescriptions = mutable.Map.empty[ByteVector32, TxDescription]
  var currentChainNode: Option[InetSocketAddress] = None
  // Txs of channels which others do not have a block after these were published
  var notSeenChannelTxids: Set[ByteVector32] = Set.empty

  // A custom signet has the same genesis block as Mutinynet, so a setting tells them apart. It needs a custom Electrum server.
  // Set in makeOperational: channels on the device can keep the app on the chain of the local data
  var onCustomSignet: Boolean = false

  // Descriptions are only kept in memory until a tx gets to a db. If an app was stopped before that then all we have is a tx itself, so its recipients are taken from there:
  // without them it would look like a tx which has nothing to do with a user, and such txs are hidden by default
  def describeSentTx(chans: Iterable[Channel], tx: Transaction, walletAddresses: List[String], chainHash: ByteVector32): TxDescription = {
    val recipients = tx.txOut.flatMap(txOut => publicKeyScriptToAddress(txOut.publicKeyScript, chainHash)).filterNot(walletAddresses.contains).distinct.toList
    TxDescription.define(chans, if (recipients.isEmpty) walletAddresses else recipients, tx)
  }

  final val dbFileNameMisc = "misc.db"
  final val dbFileNameGraph = "graph.db"
  final val dbFileNameEssential = "essential.db"

  val backupSaveWorker: ThrottledWork[Boolean, Any] = new ThrottledWork[Boolean, Any] {
    private def doAttemptStore: Unit = {
      LocalBackup.encryptAndWritePlainBackup(app, LNParams.cm.chanBag.db, dbFileNameEssential, LNParams.chainHash, LNParams.secret.seed)
      // Uncommented only in development builds
      // LocalBackup.writeCompressedGraph(app, dbFileNameGraph, LNParams.chainHash)
    }
    // A backup which silently stops updating is worse than a visible error
    def process(useDelay: Boolean, unitAfterDelay: Any): Unit = if (LocalBackup isAllowed app) try doAttemptStore catch {
      case error: Throwable => LNParams.logBag.put("channel-backup", error.toString)
    }
    // Never on the calling thread: callers include the UI thread, and a snapshot may wait for a running export
    def work(useDelay: Boolean): Observable[Any] = if (useDelay) Rx.ioQueue.delay(4.seconds) else Rx.ioQueue
  }

  final val FIAT_CODE = "fiatCode"
  final val BTC_DENOM = "btcDenom"
  final val ENSURE_TOR = "ensureTor"
  final val MAXIMIZED_VIEW = "maximizedView"
  final val LAST_TOTAL_GOSSIP_SYNC = "lastTotalGossipSync"
  final val LAST_NORMAL_GOSSIP_SYNC = "lastNormalGossipSync"
  final val CUSTOM_ELECTRUM_ADDRESS = "customElectrumAddress"
  final val CUSTOM_BACKUP_LOCATION = "customBackupLocation"
  final val SHOW_COMMUNITY = "showCommunity"
  final val GAP_LIMIT = "gapLimit"
  final val DEFAULT_GAP_LIMIT = 10
  final val HIDE_ZERO_OUTPUTS = "hideZeroOutputs"
  final val SEED_BACKUP_CONFIRMED = "seedBackupConfirmed"
  final val CUSTOM_SIGNET = "customSignet"
  // Signet chain of the local chain data and channels: MUTINYNET_ID, or CUSTOM_SIGNET_ID_PREFIX with the Electrum server of a custom signet
  final val SIGNET_CHAIN_DATA = "signetChainData"
  final val MUTINYNET_ID = "mutinynet"
  final val CUSTOM_SIGNET_ID_PREFIX = "custom:"
  // Replaced by SIGNET_CHAIN_DATA, read only to migrate
  private[this] final val HEADERS_CUSTOM_SIGNET = "headersCustomSignet"

  def useAuth: Boolean = AppLock.isEnrolled(app)
  def fiatCode: String = app.prefs.getString(FIAT_CODE, "usd")
  def ensureTor: Boolean = app.prefs.getBoolean(ENSURE_TOR, false)
  def maximizedView: Boolean = app.prefs.getBoolean(MAXIMIZED_VIEW, true)
  def showCommunity: Boolean = app.prefs.getBoolean(SHOW_COMMUNITY, true)
  def gapLimit: Int = app.prefs.getInt(GAP_LIMIT, DEFAULT_GAP_LIMIT)
  def hideZeroOutputs: Boolean = app.prefs.getBoolean(HIDE_ZERO_OUTPUTS, true)
  def seedBackupConfirmed: Boolean = app.prefs.getBoolean(SEED_BACKUP_CONFIRMED, false)
  def customSignet: Boolean = app.prefs.getBoolean(CUSTOM_SIGNET, false)

  final val CHECKED_BUTTONS = "checkedButtons"
  def getCheckedButtons(default: Set[String] = Set.empty): mutable.Set[String] = app.prefs.getStringSet(CHECKED_BUTTONS, default.asJava).asScala
  def putCheckedButtons(buttons: Set[String] = Set.empty): Unit = app.prefs.edit.putStringSet(CHECKED_BUTTONS, buttons.asJava).commit

  def denom: Denomination = {
    val denom = app.prefs.getString(BTC_DENOM, SatDenomination.sign)
    if (denom == SatDenomination.sign) SatDenomination else BtcDenomination
  }

  def customElectrumHex: String = app.prefs.getString(CUSTOM_ELECTRUM_ADDRESS, new String)

  def electrumAddress(rawAddress: String): Try[NodeAddress] = Try(nodeaddress.decode(BitVector fromValidHex rawAddress).require.value)

  def customElectrumAddress: Try[NodeAddress] = electrumAddress(customElectrumHex)

  def isSignetFlavor: Boolean = BuildConfig.FLAVOR == "signet"

  def signetIdFor(customSignet: Boolean, electrumHex: String): String =
    if (customSignet && electrumAddress(electrumHex).isSuccess) CUSTOM_SIGNET_ID_PREFIX + electrumHex else MUTINYNET_ID

  def selectedSignetId: String = signetIdFor(customSignet, customElectrumHex)

  def storedSignetId: String = {
    val migratedId = if (app.prefs.getBoolean(HEADERS_CUSTOM_SIGNET, false)) CUSTOM_SIGNET_ID_PREFIX + customElectrumHex else MUTINYNET_ID
    app.prefs.getString(SIGNET_CHAIN_DATA, migratedId)
  }

  // Closed channels are deleted from the database, so any record is a channel which needs its chain
  def channelsExist: Boolean = LNParams.cm.chanBag.all.nonEmpty

  // Server changes require zero channels; signet changes must also preserve the chain of any channel records.
  private[valet] def signetSwitchProblemByPolicy(isSignetFlavor1: Boolean,
                                                 changedElectrum: => Boolean,
                                                 channelsExist1: => Boolean,
                                                 customSignet1: Boolean,
                                                 customElectrumValid: => Boolean,
                                                 changedSignetId: => Boolean): Option[Int] =
    if (!isSignetFlavor1) None
    else if (changedElectrum && channelsExist1) Some(settings_electrum_close_channels)
    else if (customSignet1 && !customElectrumValid) Some(settings_custom_signet_no_electrum)
    else if (changedSignetId && channelsExist1) Some(settings_custom_signet_close_channels)
    else None

  def signetSwitchProblem(customSignet1: Boolean, electrumHex1: String): Option[Int] =
    signetSwitchProblemByPolicy(
      isSignetFlavor1 = isSignetFlavor,
      changedElectrum = electrumHex1 != customElectrumHex,
      channelsExist1 = channelsExist,
      customSignet1 = customSignet1,
      customElectrumValid = electrumAddress(electrumHex1).isSuccess,
      changedSignetId = signetIdFor(customSignet1, electrumHex1) != storedSignetId)

  // Puts back the settings of the chain which the local data and channels belong to
  def restoreSignetSettings(signetId: String): Unit = {
    val editor = app.prefs.edit
    if (signetId startsWith CUSTOM_SIGNET_ID_PREFIX) editor.putBoolean(CUSTOM_SIGNET, true).putString(CUSTOM_ELECTRUM_ADDRESS, signetId drop CUSTOM_SIGNET_ID_PREFIX.length)
    else editor.putBoolean(CUSTOM_SIGNET, false).remove(CUSTOM_ELECTRUM_ADDRESS)
    editor.commit
  }

  def customBackupLocation: Option[Uri] = {
    val hasIt = app.prefs.contains(CUSTOM_BACKUP_LOCATION)
    if (hasIt) {
      val dir = Try {
        Uri parse app.prefs.getString(WalletApp.CUSTOM_BACKUP_LOCATION, new String)
      }
      dir.toOption
    } else None
  }

  def isAlive: Boolean = null != txDataBag && null != lnUrlPayBag && null != chainWalletBag && null != extDataBag && null != app

  def freePossiblyUsedRuntimeResouces: Unit = {
    // Drop whatever network connections we still have
    CommsTower.workers.values.map(_.pair).foreach(CommsTower.forget)
    // Clear listeners, destroy actors, finalize state machines
    try LNParams.chainWallets.becomeShutDown catch none
    try LNParams.fiatRates.becomeShutDown catch none
    try LNParams.feeRates.becomeShutDown catch none
    try LNParams.cm.becomeShutDown catch none
    try LNParams.connectionProvider.close catch none
    // Make non-alive and non-operational`
    LNParams.secret = null
    txDataBag = null
  }

  def restart: Unit = {
    freePossiblyUsedRuntimeResouces
    require(!LNParams.isOperational, "Still operational")
    val intent = new Intent(app, ClassNames.mainActivityClass)
    val restart = Intent.makeRestartActivityTask(intent.getComponent)
    app.startActivity(restart)
    System.exit(0)
  }

  def makeAlive: Unit = {
    // Make application minimally operational (so we can check for seed in db)
    val miscInterface = new DBInterfaceSQLiteAndroidMisc(app, dbFileNameMisc)

    miscInterface txWrap {
      txDataBag = new SQLiteTx(miscInterface)
      lnUrlPayBag = new SQLiteLNUrlPay(miscInterface)
      chainWalletBag = new SQLiteChainWallet(miscInterface)
      extDataBag = new SQLiteDataExtended(miscInterface)
    }

    // In case these are needed early
    LNParams.logBag = new SQLiteLog(miscInterface)

    val (hash, params) = {
      BuildConfig.FLAVOR match {
        case "mainnet" => (Block.LivenetGenesisBlock.hash, new SyncParams)
        case "tnet3" => (Block.Testnet3GenesisBlock.hash, new TestNet3SyncParams)
        case "tnet4" => (Block.Testnet4GenesisBlock.hash, new TestNet4SyncParams)
        // Mutinynet, makeOperational changes this for a custom signet
        case "signet" => (Block.SignetGenesisBlock.hash, new SignetSyncParams)
        case "regtest" => (Block.RegtestGenesisBlock.hash, new RegtestSyncParams)
      }
    }

    LNParams.chainHash = hash
    LNParams.routerConf = RouterConf(initRouteMaxLength = 10, LNParams.maxCltvExpiryDelta)
    LNParams.ourInit = LNParams.createInit
    LNParams.syncParams = params
  }

  def makeOperational(secret: WalletSecret): Unit = {
    require(isAlive, "Application is not alive, hence can not become operational")
    // Setup may change the network choice after makeAlive, before any wallet traffic starts.
    require(!ensureTor || Build.VERSION.SDK_INT >= Build.VERSION_CODES.N, "Tor requires Android API 24+")
    LNParams.connectionProvider = if (ensureTor) new TorConnectionProvider(app) else new ClearnetConnectionProvider
    val essentialInterface = new DBInterfaceSQLiteAndroidEssential(app, dbFileNameEssential)
    val graphInterface = new DBInterfaceSQLiteAndroidGraph(app, dbFileNameGraph)
    // The mnemonic must not linger in process memory for the whole app lifetime: it stays
    // in the (encrypted) database and is re-loaded on demand when the user views it
    LNParams.secret = secret.copy(mnemonic = List.empty)

    val normalBag = new SQLiteNetwork(graphInterface, NormalChannelUpdateTable, NormalChannelAnnouncementTable, NormalExcludedChannelTable)
    val hostedBag = new SQLiteNetwork(graphInterface, HostedChannelUpdateTable, HostedChannelAnnouncementTable, HostedExcludedChannelTable)
    val payBag = new SQLitePayment(extDataBag.db, preimageDb = essentialInterface)

    val chanBag = new SQLiteChannel(essentialInterface, channelTxFeesDb = extDataBag.db) {
      override def put(data: PersistentChannelData): PersistentChannelData = {
        backupSaveWorker.replaceWork(true)
        super.put(data)
      }
    }

    // Channels belong to the signet chain of the local data, the user must close them before a switch to another signet chain
    if (isSignetFlavor && selectedSignetId != storedSignetId && chanBag.all.nonEmpty) {
      LNParams.logBag.put("signet-switch-refused", s"channels exist, stay on $storedSignetId, not $selectedSignetId")
      restoreSignetSettings(storedSignetId)
    }

    onCustomSignet = isSignetFlavor && selectedSignetId.startsWith(CUSTOM_SIGNET_ID_PREFIX)
    // Gossip peers of a custom signet are not known, as on regtest
    if (onCustomSignet) LNParams.syncParams = new RegtestSyncParams
    val currentCustomElectrum: Try[NodeAddress] = customElectrumAddress

    extDataBag.db txWrap {
      LNParams.feeRates = new FeeRates(extDataBag)
      LNParams.fiatRates = new FiatRates(extDataBag)
      LNParams.fiatRates.focused = Some(fiatCode)
    }

    val pf = new PathFinder(normalBag, hostedBag) {
      override def getLastTotalResyncStamp: Long = app.prefs.getLong(LAST_TOTAL_GOSSIP_SYNC, 0L)
      override def getLastNormalResyncStamp: Long = app.prefs.getLong(LAST_NORMAL_GOSSIP_SYNC, 0L)
      override def updateLastTotalResyncStamp(stamp: Long): Unit = app.prefs.edit.putLong(LAST_TOTAL_GOSSIP_SYNC, stamp).commit
      override def updateLastNormalResyncStamp(stamp: Long): Unit = app.prefs.edit.putLong(LAST_NORMAL_GOSSIP_SYNC, stamp).commit
      override def getExtraNodes: Set[RemoteNodeInfo] = LNParams.cm.all.values.flatMap(Channel.chanAndCommitsOpt).map(_.commits.remoteInfo).toSet
      override def getPHCExtraNodes: Set[RemoteNodeInfo] = LNParams.cm.allHostedCommits.map(_.remoteInfo).toSet
    }

    ElectrumClientPool.loadFromChainHash = {
      case _ if currentCustomElectrum.isSuccess => ElectrumServerAddress(currentCustomElectrum.get.socketAddress, SSL.DECIDE).asSome.toSet
      case Block.LivenetGenesisBlock.hash => ElectrumClientPool.readServerAddresses(app.getAssets open "servers_mainnet.json")
      case Block.Testnet3GenesisBlock.hash => ElectrumClientPool.readServerAddresses(app.getAssets open "servers_testnet3.json")
      case Block.Testnet4GenesisBlock.hash => ElectrumClientPool.readServerAddresses(app.getAssets open "servers_testnet4.json")
      case Block.SignetGenesisBlock.hash => ElectrumClientPool.readServerAddresses(app.getAssets open "servers_signet.json")
      case Block.RegtestGenesisBlock.hash => ElectrumClientPool.readServerAddresses(app.getAssets open "servers_regtest.json")
      case _ => throw new RuntimeException
    }

    CheckPoint.loadFromChainHash = {
      case Block.LivenetGenesisBlock.hash => CheckPoint.load(app.getAssets open "checkpoints_mainnet.json")
      case Block.Testnet3GenesisBlock.hash => CheckPoint.load(app.getAssets open "checkpoints_testnet3.json")
      case Block.Testnet4GenesisBlock.hash => CheckPoint.load(app.getAssets open "checkpoints_testnet4.json")
      // No checkpoints in assets: ElectrumChainSync builds a custom signet from its genesis block and the saved headers
      case Block.SignetGenesisBlock.hash if onCustomSignet => Vector.empty
      case Block.SignetGenesisBlock.hash => CheckPoint.load(app.getAssets open "checkpoints_signet.json")
      case Block.RegtestGenesisBlock.hash => Vector.empty
      case _ => throw new RuntimeException
    }

    LNParams.cm = new ChannelMaster(payBag, chanBag, extDataBag, pf)

    val params = WalletParameters(extDataBag, chainWalletBag, txDataBag, dustLimit = 546L.sat, gapLimit = WalletApp.gapLimit)

    // Headers, wallet histories and graph of one signet chain (Mutinynet or a custom signet with its Electrum server) are not valid on another one
    if (isSignetFlavor) {
      val signetId = selectedSignetId
      val editor = app.prefs.edit.putString(SIGNET_CHAIN_DATA, signetId).remove(HEADERS_CUSTOM_SIGNET)

      if (signetId != storedSignetId) {
        extDataBag.db txWrap {
          extDataBag.removeAllHeaders
          chainWalletBag.resetAllData(params.emptyPersistentDataBytes)
          txDataBag.removeAll
        }

        graphInterface txWrap {
          normalBag.clearDataTables
          normalBag.clearExcludedTable
          hostedBag.clearDataTables
          hostedBag.clearExcludedTable
        }

        editor.remove(LAST_TOTAL_GOSSIP_SYNC).remove(LAST_NORMAL_GOSSIP_SYNC)
      }

      editor.commit
    }

    val electrumPool = LNParams.loggedActor(Props(classOf[ElectrumClientPool], LNParams.blockCount, LNParams.blockTip, LNParams.chainHash, LNParams.ec), "connection-pool")
    val sync = LNParams.loggedActor(Props(classOf[ElectrumChainSync], electrumPool, params.headerDb, LNParams.chainHash), "chain-sync")
    notSeenChannelTxids = Set.empty
    val watcher = LNParams.loggedActor(Props(new ElectrumWatcher(electrumPool, sync, params.headerDb)), "channel-watcher")
    val catcher = LNParams.loggedActor(Props(new WalletEventsCatcher), "events-catcher")

    val storedWallets = chainWalletBag.listWallets.toList
    val walletExt: WalletExt =
      (WalletExt(wallets = Nil, catcher, sync, electrumPool, watcher, params) /: storedWallets) {
        case ext ~ CompleteChainWalletInfo(core: SigningWallet, _, lastBalance, label, false, _, _) => ext.copy(wallets = ext.makeSigningWalletParts(core, lastBalance, label) :: ext.wallets)
        case ext ~ CompleteChainWalletInfo(core: WatchingWallet, _, lastBalance, label, false, _, _) => ext.copy(wallets = ext.makeWatchingWallet84Parts(core, lastBalance, label) :: ext.wallets)
      }

    LNParams.chainWallets = if (walletExt.wallets.isEmpty) {
      val defaultLabel = app.getString(R.string.bitcoin_wallet)
      val core = SigningWallet(walletType = EclairWallet.BIP84, isRemovable = false)
      val wallet = walletExt.makeSigningWalletParts(core, Satoshi(0L), defaultLabel)
      walletExt.withFreshWallet(wallet)
    } else walletExt

    LNParams.feeRates.listeners += new FeeRatesListener {
      def onFeeRates(newRatesInfo: FeeRatesInfo): Unit = {
        // We may get fresh feerates after channels become OPEN
        LNParams.cm.all.values.foreach(_ process CMD_CHECK_FEERATE)
        extDataBag.putFeeRatesInfo(newRatesInfo)
      }
    }

    LNParams.fiatRates.listeners += new FiatRatesListener {
      def onFiatRates(newRatesInfo: FiatRatesInfo): Unit =
        extDataBag.putFiatRatesInfo(newRatesInfo)
    }

    // Guaranteed to fire (and update chainWallets) first
    LNParams.chainWallets.catcher ! new WalletEventsListener {
      override def onChainTipKnown(event: CurrentBlockCount): Unit = {
        LNParams.cm.initConnect
        LNParams.cm.onChainTipKnown
      }

      override def onWalletReady(event: WalletReady): Unit = LNParams.synchronized {
        // Wallet is already persisted so our only job at this point is to update runtime
        def sameXPub(wallet: ElectrumEclairWallet): Boolean = wallet.ewt.xPub == event.xPub
        LNParams.chainWallets = LNParams.chainWallets.modify(_.wallets.eachWhere(sameXPub).info) using { info =>
          // Coin control is always disabled on start, we update it later with animation to make it noticeable
          info.copy(lastBalance = event.balance, isCoinControlOn = event.excludedOutPoints.nonEmpty, waitingChange = event.waitingChange, sentTxs = event.sentTxs)
        }
      }

      // A channel was told that its funding tx is being cancelled if this one was meant to do that
      override def onTransactionRejected(event: TransactionRejected): Unit = LNParams.cm.keepFunding(event.tx)

      override def onChainMasterSelected(event: InetSocketAddress): Unit = currentChainNode = event.asSome

      override def onChainDisconnected: Unit = currentChainNode = None

      override def onChannelTxsNotSeen(event: ElectrumWatcher.ChannelTxsNotSeen): Unit = {
        notSeenChannelTxids = event.txids
        ChannelMaster.next(ChannelMaster.stateUpdateStream)
      }

      override def onTransactionReceived(event: TransactionReceived): Unit = {
        // Coins of a tx which we send are taken off a balance before anyone gets this tx, while a balance before a tx is stored with it
        val isSentByUs = LNParams.chainWallets.findByPubKey(event.xPub.publicKey).exists(_.info.sentTxs.exists(_.tx.txid == event.tx.txid))
        val balanceBefore = if (isSentByUs) BaseActivity.totalBalance + event.sent - event.received else BaseActivity.totalBalance

        def addChainTx(received: Satoshi, sent: Satoshi, description: TxDescription, isIncoming: Long): Unit = description match {
          case _: ChanFundingTxDescription => doAddChainTx(received, sent, description, isIncoming, balanceBefore - sent)
          case _ => doAddChainTx(received, sent, description, isIncoming, balanceBefore)
        }

        def doAddChainTx(received: Satoshi, sent: Satoshi, description: TxDescription, isIncoming: Long, totalBalance: MilliSatoshi): Unit = txDataBag.db txWrap {
          txDataBag.addTx(event.tx, event.depth, received, sent, event.feeOpt, event.xPub, description, isIncoming, totalBalance, LNParams.fiatRates.info.rates, event.stamp)
          txDataBag.addSearchableTransaction(description.queryText(event.tx.txid), event.tx.txid)
        }

        val fee = event.feeOpt.getOrElse(0L.sat)
        def defDescription: TxDescription = if (isSentByUs) describeSentTx(LNParams.cm.all.values, event.tx, event.walletAddreses, LNParams.chainHash) else TxDescription.define(LNParams.cm.all.values, Nil, event.tx)
        val sentTxDescription = txDescriptions.getOrElse(event.tx.txid, default = defDescription)
        if (event.sent == event.received + fee) addChainTx(event.received, event.sent, sentTxDescription, isIncoming = 1L)
        else if (event.sent > event.received) addChainTx(event.received, event.sent - event.received - fee, sentTxDescription, isIncoming = 0L)
        else addChainTx(event.received - event.sent, event.sent, TxDescription.define(LNParams.cm.all.values, event.walletAddreses, event.tx), isIncoming = 1L)
      }
    }

    // Wallets tell about txs which are still on their way as soon as they get their data, so this is only done once there is a listener for that
    for ((wallet, stored) <- walletExt.wallets.reverse zip storedWallets) wallet.walletRef ! stored.data

    pf.listeners += LNParams.cm.opm
    // Get channels and still active FSMs up and running
    LNParams.cm.all = Channel.load(Set(LNParams.cm), chanBag)
    // This inital notification will create all in/routed/out FSMs
    // It is run in a thread of channels as anything else which changes a payment: channels which are loaded may be at work there already
    scala.concurrent.Future(LNParams.cm.notifyResolvers)(Channel.channelContext)

    Rx.repeat(Rx.ioQueue.delay(1.second), Rx.incHour, 1 to Int.MaxValue).foreach { _ =>
      // We need this in case if in/out HTLC is pending for a long time and app is still open
      DelayedNotification.cancel(app, DelayedNotification.IN_FLIGHT_HTLC_TAG)
      if (LNParams.cm.channelsContainHtlc) reScheduleInFlight
    }

    Rx.repeat(Rx.ioQueue.delay(2.seconds), Rx.incHour, 1 to Int.MaxValue).foreach { _ =>
      DelayedNotification.cancel(app, DelayedNotification.WATCH_TOWER_TAG)
      if (vulnerableChannelsExist) reScheduleWatchtower
    }

    LNParams.connectionProvider doWhenReady {
      electrumPool ! ElectrumClientPool.InitConnect
      // Only schedule periodic resync if Lightning channels are being present
      if (LNParams.cm.all.nonEmpty) pf process PathFinder.CMDStartPeriodicResync

      val feeratePeriodHours = 6
      val rateRetry = Rx.retry(Rx.ioQueue.map(_ => LNParams.feeRates.reloadData), Rx.incSec, 3 to 18 by 3)
      val rateRepeat = Rx.repeat(rateRetry, Rx.incHour, feeratePeriodHours to Int.MaxValue by feeratePeriodHours)
      val feerateObs = Rx.initDelay(rateRepeat, LNParams.feeRates.info.stamp, feeratePeriodHours * 3600 * 1000L)
      feerateObs.foreach(LNParams.feeRates.updateInfo, none)

    }
  }

  def vulnerableChannelsExist: Boolean = LNParams.cm.allNormal.flatMap(Channel.chanAndCommitsOpt).exists {
    case ChanAndCommits(_, normalCommits: NormalCommits) => normalCommits.remoteNextHtlcId > 0
    case _ => false
  }

  def reScheduleWatchtower: Unit =
    DelayedNotification.schedule(app,
      DelayedNotification.WATCH_TOWER_TAG,
      title = app.getString(delayed_notify_wt_title),
      body = app.getString(delayed_notify_wt_body),
      DelayedNotification.WATCH_TOWER_PERIOD_MSEC)

  def reScheduleInFlight: Unit =
    DelayedNotification.schedule(app,
      DelayedNotification.IN_FLIGHT_HTLC_TAG,
      title = app.getString(delayed_notify_pending_payment_title),
      body = app.getString(delayed_notify_pending_payment_body),
      DelayedNotification.IN_FLIGHT_HTLC_PERIOD_MSEC)

  // Fiat conversion

  def currentRate(rates: Fiat2Btc, code: String): Try[Double] = Try(rates apply code)
  def msatInFiat(rates: Fiat2Btc, code: String)(msat: MilliSatoshi): Try[Double] = currentRate(rates, code).map(perBtc => msat.toLong * perBtc / BtcDenomination.factor)
  val currentMsatInFiatHuman: MilliSatoshi => String = msat => msatInFiatHuman(LNParams.fiatRates.info.rates, fiatCode, msat, immortan.utils.Denomination.formatFiat)

  def msatInFiatHuman(rates: Fiat2Btc, code: String, msat: MilliSatoshi, decimalFormat: DecimalFormat): String = {
    val fiatAmount: String = msatInFiat(rates, code)(msat).map(decimalFormat.format).getOrElse(default = "?")
    val formatted = LNParams.fiatRates.customFiatSymbols.get(code).map(symbol => s"$symbol$fiatAmount")
    formatted.getOrElse(s"$fiatAmount $code")
  }
}

object Vibrator {
  private val vibrator = WalletApp.app.getSystemService(classOf[android.os.Vibrator])
  def vibrate: Unit = if (null != vibrator && vibrator.hasVibrator) vibrator.vibrate(VibrationEffect.createWaveform(Array(0L, 85, 200), -1))
}

class WalletApp extends Application { me =>
  WalletApp.app = me

  lazy val foregroundServiceIntent = new Intent(me, AwaitService.awaitServiceClass)
  lazy val prefs: SharedPreferences = getSharedPreferences("prefs", Context.MODE_PRIVATE)

  private[this] lazy val metrics = getResources.getDisplayMetrics
  lazy val scrWidth: Double = metrics.widthPixels.toDouble / metrics.densityDpi
  lazy val maxDialog: Double = metrics.densityDpi * 2.3

  import android.provider.Settings.System.{FONT_SCALE, getFloat}
  // Special handling for cases when user has chosen large font and screen size is constrained
  lazy val tooFewSpace: Boolean = getFloat(getContentResolver, FONT_SCALE, 1) > 1 && scrWidth < 2.4

  lazy val dateFormat: SimpleDateFormat = DateFormat.is24HourFormat(me) match {
    case false if tooFewSpace => new SimpleDateFormat("MM/dd/yy")
    case true if tooFewSpace => new SimpleDateFormat("dd/MM/yy")
    case false => new SimpleDateFormat("MMM dd, yyyy")
    case true => new SimpleDateFormat("d MMM yyyy")
  }

  lazy val plur: (Array[String], Long) => String = getString(R.string.lang) match {
    case "eng" | "esp" | "port" | "nld" => (opts: Array[String], num: Long) => if (num == 1) opts(1) else opts(2)
    case "chn" | "jpn" => (phraseOptions: Array[String], _: Long) => phraseOptions(1)
    case "rus" | "ukr" => (phraseOptions: Array[String], num: Long) =>

      val reminder100 = num % 100
      val reminder10 = reminder100 % 10
      if (reminder100 > 10 & reminder100 < 20) phraseOptions(3)
      else if (reminder10 > 1 & reminder10 < 5) phraseOptions(2)
      else if (reminder10 == 1) phraseOptions(1)
      else phraseOptions(3)
  }

  override def attachBaseContext(base: Context): Unit = {
    super.attachBaseContext(base)
    MultiDex.install(me)
  }

  override def onCreate: Unit = runAnd(super.onCreate) {
    // Currently night theme is the only option, should be set by default
    AppCompatDelegate.setDefaultNightMode(AppCompatDelegate.MODE_NIGHT_YES)

    if (Build.VERSION.SDK_INT > Build.VERSION_CODES.N_MR1) {
      val manager = this getSystemService classOf[NotificationManager]
      val chan1 = new NotificationChannel(AwaitService.CHANNEL_ID, "Foreground notifications", NotificationManager.IMPORTANCE_LOW)
      val chan2 = new NotificationChannel(DelayedNotification.CHANNEL_ID, "Scheduled notifications", NotificationManager.IMPORTANCE_LOW)
      manager.createNotificationChannel(chan1)
      manager.createNotificationChannel(chan2)
    }

    ChannelMaster.inFinalized.foreach { _ =>
      // Delayed notification is removed when payment gets either failed or fulfilled
      if (LNParams.cm.inProcessors.isEmpty) stopService(foregroundServiceIntent)
    }

    Rx.uniqueFirstAndLastWithinWindow(ChannelMaster.stateUpdateStream, 500.millis).foreach { _ =>
      // This might be the last channel state update which clears all in-flight HTLCs
      DelayedNotification.cancel(me, DelayedNotification.IN_FLIGHT_HTLC_TAG)
      if (LNParams.cm.channelsContainHtlc) WalletApp.reScheduleInFlight
    }
  }

  override def onTrimMemory(level: Int): Unit = {
    val shouldResetUnlock = level == ComponentCallbacks2.TRIM_MEMORY_UI_HIDDEN
    if (shouldResetUnlock) AppLock.getInstance(me).setAuthenticationRequired
    super.onTrimMemory(level)
  }

  def when(thenDate: Date, simpleFormat: SimpleDateFormat, now: Long = System.currentTimeMillis): String = thenDate.getTime match {
    case tooLongAgo if now - tooLongAgo > 12960000 || tooFewSpace || WalletApp.denom == BtcDenomination => simpleFormat.format(thenDate)
    case ago => android.text.format.DateUtils.getRelativeTimeSpanString(ago, now, 0).toString
  }

  def showStickyNotification(titleRes: Int, bodyRes: Int, amount: MilliSatoshi): Unit = {
    val withTitle = foregroundServiceIntent.putExtra(AwaitService.TITLE_TO_DISPLAY, me getString titleRes)
    val bodyText = getString(bodyRes).format(WalletApp.denom.parsedWithSign(amount, Colors.cardIn, Colors.cardZero).html)
    val withBodyAction = withTitle.putExtra(AwaitService.BODY_TO_DISPLAY, bodyText).setAction(AwaitService.ACTION_SHOW)
    androidx.core.content.ContextCompat.startForegroundService(me, withBodyAction)
  }

  def userFacingError(error: Throwable): String = {
    val message = Option(error.getMessage).map(_.trim).filter(_.nonEmpty)
    // Channel exceptions are case classes which keep their details in toString and have no message
    val details = Some(error).collect { case product: Product => product.toString }
    message.orElse(details).getOrElse(me getString emergency_mode)
  }
  def quickToast(code: Int): Unit = quickToast(me getString code)
  def quickToast(error: Throwable): Unit = quickToast(userFacingError(error))
  def quickToast(msg: CharSequence): Unit = Toast.makeText(me, msg, Toast.LENGTH_LONG).show
  def plurOrZero(num: Long, opts: Array[String] = Array.empty): String = if (num > 0) plur(opts, num).format(num) else opts(0)
  def clipboardManager: ClipboardManager = getSystemService(Context.CLIPBOARD_SERVICE).asInstanceOf[ClipboardManager]
  def getBufferUnsafe: String = clipboardManager.getPrimaryClip.getItemAt(0).getText.toString

  def inputMethodManager: InputMethodManager = getSystemService(Context.INPUT_METHOD_SERVICE).asInstanceOf[InputMethodManager]
  def showKeys(field: EditText): Unit = try inputMethodManager.showSoftInput(field, InputMethodManager.SHOW_IMPLICIT) catch none
  def hideKeys(field: EditText): Unit = try inputMethodManager.hideSoftInputFromWindow(field.getWindowToken, 0) catch none

  def copy(text: String): Unit = {
    val bufferContent = ClipData.newPlainText("wallet", text)
    clipboardManager.setPrimaryClip(bufferContent)
    quickToast(copied_to_clipboard)
  }
}
