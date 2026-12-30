package fr.acinq.eclair.blockchain.electrum

import akka.actor.{ActorRef, FSM, OneForOneStrategy, PoisonPill, Props, SupervisorStrategy, Terminated}
import fr.acinq.bitcoin.DeterministicWallet._
import fr.acinq.bitcoin._
import fr.acinq.eclair.blockchain.BroadcastResult
import fr.acinq.eclair.blockchain.EclairWallet._
import fr.acinq.eclair.blockchain.bitcoind.rpc.Error
import fr.acinq.eclair.blockchain.electrum.Blockchain.RETARGETING_PERIOD
import fr.acinq.eclair.blockchain.electrum.ElectrumClient._
import fr.acinq.eclair.blockchain.electrum.ElectrumWallet._
import fr.acinq.eclair.blockchain.electrum.db.sqlite.SqliteWalletDb.persistentDataCodec
import fr.acinq.eclair.blockchain.electrum.db.{HeaderDb, WalletDb}
import fr.acinq.eclair.blockchain.fee.FeeratePerKw
import fr.acinq.eclair.transactions.Transactions
import immortan.crypto.Tools._
import immortan.sqlite.SQLiteTx
import scodec.bits.ByteVector

import scala.annotation.tailrec
import scala.collection.immutable
import scala.concurrent.duration._
import scala.util.{Success, Try}


class ElectrumWallet(client: ActorRef, chainSync: ActorRef, params: WalletParameters, ewt: ElectrumWalletType) extends FSM[State, ElectrumData] {

  def checkTiming: BroadcastCheck.Timing = BroadcastCheck.DEFAULT_TIMING

  // A check which is restarted would forget which servers have got a tx from us, so it is started again on a next occasion
  override val supervisorStrategy: SupervisorStrategy = OneForOneStrategy(loggingEnabled = false) { case _ => SupervisorStrategy.stop }

  private var checks: Map[ActorRef, RunningCheck] = Map.empty

  def isChecked(txid: ByteVector32): Boolean = checks.values.exists(_.tx.txid == txid)

  def startCheck(sent: SentTx, isNew: Boolean, requester: Option[ActorRef]): Unit = {
    val (pool, timing, ec) = (client, checkTiming, context.dispatcher)
    val check = context actorOf Props(new BroadcastCheck(sent.tx :: Nil, sent.sentTo, isNew, toAll = false, pool, timing)(ec))
    checks += check -> RunningCheck(sent.tx, isNew, requester)
    context watch check
  }

  // These are not known to be in a network: maybe a server has kept a tx to itself, or an app was closed before it was known
  def checkWaitingTxs(data: ElectrumData): Unit =
    for (sent <- data.currentSentTxs if data.waitingTxs.contains(sent) && !isChecked(sent.tx.txid)) {
      if (!data.transactions.contains(sent.tx.txid)) publishSentTx(data, sent.tx)
      startCheck(sent, isNew = false, requester = None)
    }

  // A user must see a tx even if a server does not list it
  def publishSentTx(data: ElectrumData, tx: Transaction): Unit = data.computeTransactionDelta(tx) foreach { delta =>
    context.system.eventStream publish data.transactionReceived(tx, delta.feeOpt, delta.received, delta.sent, ewt.xPub, params.headerDb)
  }

  def checkFinished(check: ActorRef, data: ElectrumData, isSeen: Boolean, error: Option[Error]): ElectrumData = {
    val RunningCheck(tx, _, requester, _) = checks(check)
    checks -= check

    val data1 = persistAndNotify(data.withSentTxStatus(tx.txid, if (isSeen) SentTx.SEEN else SentTx.NOT_SEEN))
    // A tx which was sent long ago is looked for on each connection, so this is only told right after it is sent, and not if it is replaced or mined already
    val isWanted = data1.currentSentTxs.exists(sent => sent.tx.txid == tx.txid && sent.status == SentTx.NOT_SEEN)
    if (isWanted && requester.isDefined) context.system.eventStream publish TransactionNotSeen(tx, error.map(BroadcastResult.shownReason), ewt.xPub)
    data1
  }

  def persistAndNotify(data0: ElectrumData): ElectrumData = {
    val data = data0.withoutSettledTxs
    setTimer(KEY_REFILL, KEY_REFILL, 100.millis, repeat = false)
    if (data.lastReadyMessage contains data.currentReadyMessage) return data
    val data1 = data.copy(lastReadyMessage = data.currentReadyMessage.asSome)
    params.walletDb.persist(data1.toPersistent, data1.balance, ewt.xPub.publicKey)
    context.system.eventStream.publish(data1.currentReadyMessage)
    data1
  }

  // A reorg may replace a block with our tx (also while we were offline): its proof goes, and its history and proof are asked for again
  def withChain(data: ElectrumData, blockchain1: Blockchain): ElectrumData = {
    val staleTxids = data.proofs.collect { case (txid, proof) if blockchain1.getHeader(proof.blockHeight).exists(_.hashMerkleRoot != proof.root) => txid }.toSet
    val staleScriptHashes = data.history.collect { case (scriptHash, items) if items.exists(staleTxids contains _.txHash) => scriptHash }.toSet
    for (scriptHash <- staleScriptHashes) client ! ElectrumClient.GetScriptHashHistory(scriptHash)

    val data1 = data.copy(blockchain = blockchain1, proofs = data.proofs -- staleTxids, pendingHistoryRequests = data.pendingHistoryRequests ++ staleScriptHashes)
    if (staleTxids.isEmpty) data1 else data1.withOverridingTxids
  }

  context.system.eventStream.subscribe(channel = classOf[Blockchain], subscriber = self)

  client ! ElectrumClient.AddStatusListener(self)

  startWith(DISCONNECTED, null)

  when(DISCONNECTED) {
    case Event(raw: ByteVector, null) =>
      // Serialized data may become big with much usage
      // Deserialzie it in this dedicated thread to not slow down UI

      val persisted = Try(persistentDataCodec.decode(raw.toBitVector).require.value).getOrElse(params.emptyPersistentData)
      val firstAccountKeys = for (idx <- math.max(persisted.accountKeysCount - 1500, 0) until persisted.accountKeysCount) yield derivePublicKey(ewt.accountMaster, idx)
      val firstChangeKeys = for (idx <- math.max(persisted.changeKeysCount - 1500, 0) until persisted.changeKeysCount) yield derivePublicKey(ewt.changeMaster, idx)

      val data = ElectrumData(ewt, Blockchain(ewt.chainHash, checkpoints = Vector.empty, headersMap = Map.empty, bestchain = Vector.empty), firstAccountKeys.toVector, firstChangeKeys.toVector,
        persisted.excludedOutPoints, persisted.status, persisted.transactions, persisted.overriddenPendingTxids, persisted.history, persisted.proofs, pendingHistoryRequests = Set.empty,
        pendingHeadersRequests = Set.empty, pendingTransactionRequests = Set.empty, pendingTransactions = persisted.pendingTransactions,
        sentTxs = persisted.sentTxs.map(_.withoutCheck)).withoutForgedTxs

      // A user must see change and state of txs which are on their way at once, there may be no connection for a long time
      if (data.sentTxs.nonEmpty) context.system.eventStream publish data.currentReadyMessage
      stay using data

    case Event(blockchain1: Blockchain, data) =>
      for (scriptHash <- data.accountKeyMap.keys) client ! ElectrumClient.ScriptHashSubscription(scriptHash, self)
      for (scriptHash <- data.changeKeyMap.keys) client ! ElectrumClient.ScriptHashSubscription(scriptHash, self)
      val data1 = persistAndNotify(withChain(data, blockchain1))
      checkWaitingTxs(data1)
      goto(RUNNING) using data1
  }

  when(RUNNING) {
    case Event(blockchain1: Blockchain, data) =>
      val data1 = withChain(data, blockchain1)
      data1.pendingMerkleResponses.foreach(self.!)
      stay using persistAndNotify(data1)

    case Event(ForceResync, data) =>
      val scriptHashes = data.accountKeyMap.keys ++ data.changeKeyMap.keys
      val usedScriptHashes = scriptHashes.filter(hash => data.status.get(hash).exists(_.nonEmpty) || data.history.contains(hash)).toSet

      // Subscribe again to get a current status of every derived key, exactly as it happens when a wallet gets initialized,
      // then ask for a history of used keys again: a server sends a full list of transactions related to each of them,
      // stale unspents and missing parent transactions are found and corrected as these responses come in
      for (scriptHash <- scriptHashes) client ! ElectrumClient.ScriptHashSubscription(scriptHash, self)
      for (scriptHash <- usedScriptHashes) client ! ElectrumClient.GetScriptHashHistory(scriptHash)

      // An excluded outpoint which is not seen as unspent anymore can not be spent by us anyway, so stop keeping it
      val excludedOutPoints1 = data.excludedOutPoints intersect data.unExcludedUtxos.map(_.item.outPoint)

      // Pending requests are dropped because we ask for the same data again right here
      val data1 = data.copy(excludedOutPoints = excludedOutPoints1, pendingHistoryRequests = usedScriptHashes,
        pendingTransactionRequests = Set.empty, pendingHeadersRequests = Set.empty)
      stay using persistAndNotify(data1)

    case Event(ElectrumClient.ScriptHashSubscriptionResponse(scriptHash, _), data) if !data.accountKeyMap.contains(scriptHash) && !data.changeKeyMap.contains(scriptHash) => stay

    // Unused keys get the same empty status on each subscription: these go to the unchanged status case below and are not persisted
    case Event(ElectrumClient.ScriptHashSubscriptionResponse(scriptHash, status), data) if status.isEmpty && (!data.status.get(scriptHash).contains(status) || data.hasUnconfirmedHistory(scriptHash)) =>
      val history1 = data.history.get(scriptHash).map(_ filter data.wasConfirmed).map(data.history.updated(scriptHash, _)).getOrElse(data.history)
      val data1 = data.copy(status = data.status.updated(scriptHash, status), history = history1)
      stay using persistAndNotify(data1)

    case Event(ElectrumClient.ScriptHashSubscriptionResponse(scriptHash, status), data) if data.status.get(scriptHash).contains(status) =>
      val missing = data.history.getOrElse(scriptHash, Nil).map(item => item.txHash -> item.height).toMap -- data.transactions.keySet -- data.pendingTransactionRequests

      missing.foreach { case (txid, height) =>
        client ! GetTransaction(txid, contextOpt = None)
        client ! GetMerkle(txid, height)
      }

      if (missing.nonEmpty) {
        // Emptiness check is an optimization to not recalculate internal data values on each scriptHashResponse event
        val data1 = data.copy(pendingTransactionRequests = data.pendingTransactionRequests ++ missing.keySet)
        stay using persistAndNotify(data1)
      } else stay

    case Event(ElectrumClient.ScriptHashSubscriptionResponse(scriptHash, status), data) =>
      val data1 = data.copy(status = data.status.updated(scriptHash, status), pendingHistoryRequests = data.pendingHistoryRequests + scriptHash)
      client ! ElectrumClient.GetScriptHashHistory(scriptHash)
      stay using persistAndNotify(data1)

    case Event(ElectrumClient.GetScriptHashHistoryResponse(scriptHash, items), data) =>
      val pendingHeadersRequests1 = collection.mutable.HashSet.empty[GetHeaders]
      pendingHeadersRequests1 ++= data.pendingHeadersRequests

      // Only a proven item stays when a server does not list it: an item which a reorg removed has no proof
      val shadowItems = for {
        existingItems <- data.history.get(scriptHash).toList
        item <- existingItems if !items.exists(_.txHash == item.txHash) && data.proofs.contains(item.txHash)
      } yield item

      val items1 = items ++ shadowItems

      def downloadHeadersIfMissing(height: Int): Unit = {
        if (data.blockchain.getHeader(height).orElse(params.headerDb getHeader height).isEmpty) {
          // we don't have this header because it is older than our checkpoints => request the entire chunk
          val request = GetHeaders(height / RETARGETING_PERIOD * RETARGETING_PERIOD, RETARGETING_PERIOD)
          if (pendingHeadersRequests1 contains request) return
          pendingHeadersRequests1.add(request)
          chainSync ! request
        }
      }

      def process(txid: ByteVector32, height: Int): Unit = {
        if (data.proofs.contains(txid) || height < 1) return
        downloadHeadersIfMissing(height)
        client ! GetMerkle(txid, height)
      }

      val pendingTransactionRequests1 = items1.foldLeft(data.pendingTransactionRequests) {
        case (hashes, item) if !data.transactions.contains(item.txHash) && !data.pendingTransactionRequests.contains(item.txHash) =>
          client ! GetTransaction(item.txHash)
          process(item.txHash, item.height)
          hashes + item.txHash

        case (hashes, item) =>
          process(item.txHash, item.height)
          hashes
      }

      val data1 = data.copy(history = data.history.updated(scriptHash, items1),
        pendingHistoryRequests = data.pendingHistoryRequests - scriptHash,
        pendingTransactionRequests = pendingTransactionRequests1,
        pendingHeadersRequests = pendingHeadersRequests1.toSet)

      // A tx which leaves a history (replaced or dropped from mempool) or comes back may change which of conflicting txs wins
      val txidsChanged = data.history.getOrElse(scriptHash, Nil).map(_.txHash).toSet != items1.map(_.txHash).toSet
      val data2 = persistAndNotify(if (txidsChanged) data1.withOverridingTxids else data1)
      // Our server does not have a tx anymore, so others may not have it too
      if (data.sentTxs.exists(sent => data.isListed(sent.tx.txid) && !data2.isListed(sent.tx.txid))) checkWaitingTxs(data2)
      stay using data2

    // It is not us who have made this tx: if it was shown to a user as a sent one then its fee bump would be signed by us and would pay to whoever is in it
    case Event(GetTransactionResponse(tx, _), data) if data.isForged(tx) =>
      // Better disconnect from a server which gives it, a next one is asked for this tx again if it lists it too
      // A tx which waited for its parents comes from this wallet itself, its client can not be told apart then
      if (sender != self) sender ! PoisonPill
      val pendingTransactions1 = data.pendingTransactions.filterNot(_.txid == tx.txid)
      stay using persistAndNotify(data.copy(pendingTransactionRequests = data.pendingTransactionRequests - tx.txid, pendingTransactions = pendingTransactions1))

    case Event(GetTransactionResponse(tx, contextOpt), data) =>
      val clearedExcludedOutPoints: List[OutPoint] = data.excludedOutPoints diff tx.txIn.map(_.outPoint)
      // Even though we have excluded some utxos in this wallet user may still spend them from other wallet, so clear excluded outpoints here
      val data1 = data.copy(pendingTransactionRequests = data.pendingTransactionRequests - tx.txid, excludedOutPoints = clearedExcludedOutPoints)

      data.computeTransactionDelta(tx) map { case TransactionDelta(_, feeOpt, received, sent) =>
        for (pendingTx <- data.pendingTransactions) self ! GetTransactionResponse(pendingTx, contextOpt)
        context.system.eventStream publish data.transactionReceived(tx, feeOpt, received, sent, ewt.xPub, params.headerDb)
        val data2 = data1.copy(transactions = data.transactions.updated(tx.txid, tx), pendingTransactions = Nil)
        stay using persistAndNotify(data2.withOverridingTxids)
      } getOrElse {
        // We are currently missing parents for this transaction, keep waiting
        val data2 = data1.copy(pendingTransactions = data.pendingTransactions :+ tx)
        stay using persistAndNotify(data2)
      }

    case Event(response @ GetMerkleResponse(txid, _, height, _, _), data) =>
      val request = GetHeaders(height / RETARGETING_PERIOD * RETARGETING_PERIOD, RETARGETING_PERIOD)
      val data0 = data.copy(pendingMerkleResponses = data.pendingMerkleResponses - response)

      data.blockchain.getHeader(height) orElse params.headerDb.getHeader(height) match {
        case Some(existingHeader) if existingHeader.hashMerkleRoot == response.root && data.isTxKnown(txid) =>
          val data1 = data0.copy(proofs = data.proofs.updated(txid, response))
          stay using persistAndNotify(data1.withOverridingTxids)

        case Some(existingHeader) if existingHeader.hashMerkleRoot == response.root =>
          stay using data0

        case None if data.pendingHeadersRequests.contains(request) =>
          stay using data.copy(pendingMerkleResponses = data.pendingMerkleResponses + response)

        case None =>
          chainSync ! request
          val data1 = data.copy(pendingHeadersRequests = data.pendingHeadersRequests + request)
          stay using data1.copy(pendingMerkleResponses = data1.pendingMerkleResponses + response)

        case _ =>
          // Something is wrong with this client, better disconnect from it
          // A response which waited for its header comes from this wallet itself, its client can not be told apart then
          if (sender != self) sender ! PoisonPill
          stay using data0.copy(transactions = data.transactions - txid)
      }

    case Event(ElectrumClient.BroadcastTransaction(tx), data) if data.proofs.contains(tx.txid) || data.sentTxs.exists(_.tx.txid == tx.txid) && !data.isWaiting(tx.txid) =>
      // There is no need to send it again: it is in a block, or a network is known to have it
      stay replying ElectrumClient.BroadcastTransactionResponse(tx)

    case Event(ElectrumClient.BroadcastTransaction(tx), data) if data.spendsOurCoins(tx) =>
      val isNew = !data.isWaiting(tx.txid) && !data.isListed(tx.txid)
      // It is stored before anyone gets it, so its coins are not spent twice whatever happens next
      val data1 = persistAndNotify(data withSentTx tx)
      for (sent <- data1.sentTxs if sent.tx.txid == tx.txid && !isChecked(tx.txid)) startCheck(sent, isNew, sender.asSome)
      // There is no need to send a tx which this one is meant to replace, or anything which depends on that tx
      val replaced = (data1.sentTxs.map(_.tx) ++ checks.values.map(_.tx)).filter(other => ElectrumWatcher.isConflict(other, tx)).map(_.txid).toSet
      val dropped = data1.withDescendants(replaced)
      for ((check, running) <- checks if dropped contains running.tx.txid) context stop check
      if (isNew) stay using data1 else stay using data1 replying ElectrumClient.BroadcastTransactionResponse(tx)

    case Event(bc: ElectrumClient.BroadcastTransaction, _) =>
      client forward bc
      stay
  }

  whenUnhandled {
    case Event(BroadcastCheck.SentTo(txid, operator), data) =>
      stay using persistAndNotify(data.withSentTxServer(txid, operator))

    case Event(BroadcastCheck.Answer(_, errorOpt), data) if checks.contains(sender) =>
      val check = checks(sender)

      // One who sends a tx again has got an answer already, and so has one whose tx is refused by a server which was silent for too long
      if (check.isNew && !check.isAnswered) check.requester.foreach(_ ! ElectrumClient.BroadcastTransactionResponse(check.tx, errorOpt))

      errorOpt match {
        case Some(error) =>
          checks -= sender
          val data1 = persistAndNotify(data withoutSentTx check.tx.txid)
          // A user was told that it is sent
          if (check.isAnswered) context.system.eventStream publish TransactionRejected(check.tx, BroadcastResult.shownReason(error), ewt.xPub)
          // A tx which this one was meant to replace is still on its way then
          if (stateName == RUNNING) checkWaitingTxs(data1)
          stay using data1

        case None =>
          checks += sender -> check.copy(isAnswered = true)
          if (check.isNew) publishSentTx(data, check.tx)
          stay
      }

    case Event(BroadcastCheck.Result(_, isSeen, errorOpt), data) if checks.contains(sender) =>
      stay using checkFinished(sender, data, isSeen, errorOpt)

    case Event(Terminated(check), data) if checks.contains(check) =>
      // It could be stopped before its first answer
      for (requester <- checks(check).requester if !checks(check).isAnswered) requester ! ElectrumClient.BroadcastTransactionResponse(checks(check).tx)
      stay using checkFinished(check, data, isSeen = false, error = None)

    case Event(_: Terminated, _) =>
      stay

    case Event(ForceResync, _) =>
      // A wallet which is not running gets a full resync anyway once it connects
      stay

    case Event(tx: Transaction, data) =>
      val doubleSpendTrials: Option[Boolean] = for {
        spendingTxid <- data.overriddenPendingTxids.get(tx.txid)
        spendingBlockHeight <- data.proofs.get(spendingTxid).map(_.blockHeight)
      } yield data.computeDepth(spendingBlockHeight) > 0

      val depth = data.depth(tx.txid)
      val stamp = data.timestamp(tx.txid, params.headerDb)
      // A replacing tx may not touch this wallet at all (a payer sends coins back to self), then only a missing history item tells
      // A tx which we have sent is not dropped if a server does not list it: it may be in a network, or a wallet is going to send it again
      val isDropped = stateName == RUNNING && data.isUnlisted(tx.txid) && !data.sentTxs.exists(_.tx.txid == tx.txid)
      // An older version could have shown a forged tx to a user, it stays in a list of txs but is never going to be confirmed
      val isDoubleSpent = doubleSpendTrials.contains(true) || isDropped || depth < 1 && data.isForged(tx)
      stay replying IsDoubleSpentResponse(tx, depth, stamp, isDoubleSpent)

    case Event(GetCurrentReceiveAddresses, data) =>
      val changeKey = data.firstUnusedChangeKeys.headOption.getOrElse(data.changeKeys.head)
      val sortredAccountKeys = data.firstUnusedAccountKeys.toList.sortBy(_.path.lastChildNumber)
      stay replying GetCurrentReceiveAddressesResponse(sortredAccountKeys, changeKey, ewt)

    case Event(ElectrumClient.ElectrumDisconnected, data) => goto(DISCONNECTED) using data.reset

    case Event(ProvideExcludedOutPoints(excluded), data) =>
      val data1 = data.copy(excludedOutPoints = excluded)
      stay using persistAndNotify(data1)

    case Event(GetData, data) => stay replying GetDataResponse(data)

    case Event(CompleteTransaction(pubKeyScriptToAmount, feeRatePerKw, sequenceFlag), data) =>
      val txOuts = for (Tuple2(script, amount) <- pubKeyScriptToAmount) yield TxOut(amount, script)
      val tx = Transaction(version = 2, txIn = Nil, txOut = txOuts.toList, lockTime = 0)

      val resultTry = data.completeTransaction(tx, feeRatePerKw, params.dustLimit, sequenceFlag, data.utxos)
      val resultTry1 = for (res <- resultTry) yield res.copy(pubKeyScriptToAmount = pubKeyScriptToAmount)
      stay replying resultTry1

    case Event(SendAll(publicKeyScript, pubKeyScriptToAmount, feeRatePerKw, sequenceFlag, fromOutpoints, extraOutUtxos), data) =>
      val inUtxos = if (fromOutpoints.nonEmpty) data.utxos.filter(utxo => fromOutpoints contains utxo.item.outPoint) else data.utxos
      stay replying data.spendAll(publicKeyScript, pubKeyScriptToAmount, inUtxos, extraOutUtxos, feeRatePerKw, params.dustLimit, sequenceFlag)

    case Event(bump: RBFBump, data) if bump.tx.txIn.forall(_.sequence <= OPT_IN_FULL_RBF) => stay replying data.rbfBump(bump, params.dustLimit)
    // A funding tx does not signal RBF, but if nobody has it then nothing else can release its coins
    case Event(reroute: RBFReroute, data) if reroute.tx.txIn.forall(_.sequence <= OPT_IN_FULL_RBF) || data.isNotSeen(reroute.tx.txid) => stay replying data.rbfReroute(reroute, params.dustLimit)

    case Event(_: RBFBump, _) => stay replying RBFResponse(RBF_DISABLED.asLeft)
    case Event(_: RBFReroute, _) => stay replying RBFResponse(RBF_DISABLED.asLeft)

    case Event(ElectrumClient.BroadcastTransaction(tx), _) =>
      stay replying ElectrumClient.BroadcastTransactionResponse(tx, NOT_CONNECTED.asSome)

    case Event(KEY_REFILL, data) if data.firstUnusedChangeKeys.size < params.gapLimit =>
      val newKey = derivePublicKey(ewt.changeMaster, data.changeKeys.last.path.lastChildNumber + 1)
      val newKeyScriptHash = computeScriptHash(ewt writePublicKeyScriptHash newKey.publicKey)
      val status1 = data.status.updated(newKeyScriptHash, new String)

      val data1 = data.copy(status = status1, changeKeys = data.changeKeys :+ newKey)
      client ! ElectrumClient.ScriptHashSubscription(newKeyScriptHash, self)
      stay using persistAndNotify(data1)

    case Event(KEY_REFILL, data) if data.firstUnusedAccountKeys.size < params.gapLimit =>
      val newKey = derivePublicKey(ewt.accountMaster, data.accountKeys.last.path.lastChildNumber + 1)
      val newKeyScriptHash = computeScriptHash(ewt writePublicKeyScriptHash newKey.publicKey)
      val status1 = data.status.updated(newKeyScriptHash, new String)

      val data1 = data.copy(status = status1, accountKeys = data.accountKeys :+ newKey)
      client ! ElectrumClient.ScriptHashSubscription(newKeyScriptHash, self)
      stay using persistAndNotify(data1)
  }

  initialize
}

object ElectrumWallet {
  type TxOutOption = Option[TxOut]
  type TxHistoryItemList = List[TransactionHistoryItem]

  final val KEY_REFILL = "key-refill"

  // A tx is not sent and not stored
  val NOT_CONNECTED: Error = Error(code = -1, "wallet is not connected")

  // A requester has sent a tx and waits for an answer, there is none if a wallet looks for a tx on its own
  case class RunningCheck(tx: Transaction, isNew: Boolean, requester: Option[ActorRef], isAnswered: Boolean = false)

  // RBF
  final val GENERATION_FAIL = 0
  final val PARENTS_MISSING = 1
  final val FOREIGN_INPUTS = 2
  final val RBF_DISABLED = 3
  final val FORGED_TX = 4

  sealed trait State
  case object DISCONNECTED extends State
  case object WAITING_FOR_TIP extends State
  case object SYNCING extends State
  case object RUNNING extends State

  sealed trait Request
  sealed trait Response

  sealed trait GenerateTxResponse extends Response {
    def withReplacedTx(tx: Transaction): GenerateTxResponse
    val pubKeyScriptToAmount: Map[ByteVector, Satoshi]
    val data: ElectrumData
    val tx: Transaction
    val fee: Satoshi
  }

  case object GetData extends Request
  case class GetDataResponse(data: ElectrumData) extends Response

  case object ForceResync extends Request

  case class ProvideExcludedOutPoints(excludedOutPoints: List[OutPoint] = Nil) extends Request

  case object GetCurrentReceiveAddresses extends Request
  case class GetCurrentReceiveAddressesResponse(keys: List[ExtendedPublicKey], changeKey: ExtendedPublicKey, ewt: ElectrumWalletType) extends Response {
    def firstAccountAddress: String = ewt.textAddress(keys.head)
    def changeAddress: String = ewt.textAddress(changeKey)
  }

  case class CompleteTransaction(pubKeyScriptToAmount: Map[ByteVector, Satoshi], feeRatePerKw: FeeratePerKw, sequenceFlag: Long) extends Request
  case class CompleteTransactionResponse(pubKeyScriptToAmount: Map[ByteVector, Satoshi], data: ElectrumData, tx: Transaction, fee: Satoshi) extends GenerateTxResponse {
    override def withReplacedTx(tx1: Transaction): CompleteTransactionResponse = copy(tx = tx1)
  }

  case class SendAll(publicKeyScript: ByteVector, pubKeyScriptToAmount: Map[ByteVector, Satoshi], feeRatePerKw: FeeratePerKw, sequenceFlag: Long, fromOutpoints: Set[OutPoint], extraUtxos: List[TxOut] = Nil) extends Request
  case class SendAllResponse(pubKeyScriptToAmount: Map[ByteVector, Satoshi], data: ElectrumData, tx: Transaction, fee: Satoshi) extends GenerateTxResponse {
    override def withReplacedTx(tx1: Transaction): SendAllResponse = copy(tx = tx1)
  }

  case class RBFBump(tx: Transaction, feeRatePerKw: FeeratePerKw, sequenceFlag: Long) extends Request
  case class RBFReroute(tx: Transaction, feeRatePerKw: FeeratePerKw, publicKeyScript: ByteVector, sequenceFlag: Long) extends Request
  case class RBFResponse(result: Either[Int, GenerateTxResponse] = GENERATION_FAIL.asLeft) extends Response

  case class ChainFor(target: ActorRef) extends Request

  case class IsDoubleSpentResponse(tx: Transaction, depth: Long, stamp: Long, isDoubleSpent: Boolean) extends Response

  sealed trait WalletEvent { val xPub: ExtendedPublicKey }
  case class TransactionReceived(tx: Transaction, depth: Long, stamp: Long, received: Satoshi, sent: Satoshi, walletAddreses: List[String], xPub: ExtendedPublicKey, feeOpt: Option[Satoshi] = None) extends WalletEvent
  case class TransactionNotSeen(tx: Transaction, reason: Option[String], xPub: ExtendedPublicKey) extends WalletEvent
  // A server has refused a tx after a user was told that it is sent: nobody has it, and its coins are not reserved anymore
  case class TransactionRejected(tx: Transaction, reason: String, xPub: ExtendedPublicKey) extends WalletEvent
  case class WalletReady(balance: Satoshi, height: Long, heightsCode: Int, xPub: ExtendedPublicKey, unExcludedUtxos: Seq[Utxo], excludedOutPoints: List[OutPoint] = Nil,
                         waitingChange: Satoshi = Satoshi(0L), sentTxs: List[SentTx] = Nil) extends WalletEvent
}

object SentTx {
  final val CHECKING = 0
  final val NOT_SEEN = 1
  final val SEEN = 2
}

// A tx which we have sent, it is kept until a block has it. Servers which have got it from us are not asked if a network has it
case class SentTx(tx: Transaction, status: Int = SentTx.CHECKING, sentTo: Set[String] = Set.empty) {
  lazy val spentOutPoints: Set[OutPoint] = tx.txIn.map(_.outPoint).toSet

  def conflictsWith(other: Transaction): Boolean = other.txid != tx.txid && other.txIn.exists(spentOutPoints contains _.outPoint)

  // An app was closed before a check was over
  def withoutCheck: SentTx = if (status == SentTx.CHECKING) copy(status = SentTx.NOT_SEEN) else this
}

case class Utxo(key: ExtendedPublicKey, item: ElectrumClient.UnspentItem)

case class AccountAndXPrivKey(xPriv: ExtendedPrivateKey, master: ExtendedPrivateKey)

case class TransactionDelta(spentUtxos: Seq[Utxo], feeOpt: Option[Satoshi], received: Satoshi, sent: Satoshi)

case class WalletParameters(headerDb: HeaderDb, walletDb: WalletDb, txDb: SQLiteTx, dustLimit: Satoshi, gapLimit: Int = MAX_RECEIVE_ADDRESSES) {
  lazy val emptyPersistentData: PersistentData = PersistentData(accountKeysCount = gapLimit, changeKeysCount = gapLimit)
  lazy val emptyPersistentDataBytes: ByteVector = persistentDataCodec.encode(emptyPersistentData).require.toByteVector
}

case class ElectrumData(ewt: ElectrumWalletType, blockchain: Blockchain,
                        accountKeys: Vector[ExtendedPublicKey], changeKeys: Vector[ExtendedPublicKey], excludedOutPoints: List[OutPoint],
                        status: Map[ByteVector32, String], transactions: Map[ByteVector32, Transaction], overriddenPendingTxids: Map[ByteVector32, ByteVector32],
                        history: Map[ByteVector32, TxHistoryItemList], proofs: Map[ByteVector32, GetMerkleResponse], pendingHistoryRequests: Set[ByteVector32] = Set.empty,
                        pendingTransactionRequests: Set[ByteVector32] = Set.empty, pendingHeadersRequests: Set[GetHeaders] = Set.empty, pendingTransactions: List[Transaction] = Nil,
                        pendingMerkleResponses: Set[GetMerkleResponse] = Set.empty, lastReadyMessage: Option[WalletReady] = None,
                        sentTxs: List[SentTx] = Nil) { me =>

  lazy val publicScriptAccountMap: Map[ByteVector, ExtendedPublicKey] = accountKeys.map(key => ewt.writePublicKeyScriptHash(key.publicKey) -> key).toMap
  lazy val publicScriptChangeMap: Map[ByteVector, ExtendedPublicKey] = changeKeys.map(key => ewt.writePublicKeyScriptHash(key.publicKey) -> key).toMap
  lazy val publicScriptMap: Map[ByteVector, ExtendedPublicKey] = publicScriptAccountMap ++ publicScriptChangeMap

  lazy val accountKeyMap: Map[ByteVector32, ExtendedPublicKey] = for (Tuple2(serialized, key) <- publicScriptAccountMap) yield (computeScriptHash(serialized), key)
  lazy val changeKeyMap: Map[ByteVector32, ExtendedPublicKey] = for (Tuple2(serialized, key) <- publicScriptChangeMap) yield (computeScriptHash(serialized), key)

  lazy val currentReadyMessage: WalletReady = WalletReady(balance, blockchain.height, proofs.hashCode + transactions.hashCode, ewt.xPub,
    unExcludedUtxos.filterNot(isReserved), excludedOutPoints, waitingChange, sentTxs)

  lazy val firstUnusedAccountKeys: immutable.Iterable[ExtendedPublicKey] = accountKeyMap.collect {
    case (nonExistentScriptHash, privKey) if !status.contains(nonExistentScriptHash) => privKey
    case (emptyScriptHash, privKey) if status(emptyScriptHash) == new String => privKey
  }

  lazy val firstUnusedChangeKeys: immutable.Iterable[ExtendedPublicKey] = {
    val usedChangeNumbers = (transactions.values ++ sentTxs.map(_.tx)).flatMap(_.txOut).map(_.publicKeyScript).flatMap(publicScriptChangeMap.get).map(_.path.lastChildNumber).toSet
    changeKeys.collect { case unusedChangeKey if !usedChangeNumbers.contains(unusedChangeKey.path.lastChildNumber) => unusedChangeKey }
  }

  lazy val unExcludedUtxos: Seq[Utxo] = {
    history.toSeq.flatMap { case (scriptHash, historyItems) =>
      accountKeyMap.get(scriptHash) orElse changeKeyMap.get(scriptHash) map { key =>
        // We definitely have a private key generated for corresponding scriptHash here

        val unspents = for {
          item <- historyItems
          tx <- transactions.get(item.txHash).toList
          if !overriddenPendingTxids.contains(tx.txid)
          (txOut, index) <- tx.txOut.zipWithIndex if computeScriptHash(txOut.publicKeyScript) == scriptHash
          unspent = ElectrumClient.UnspentItem(item.txHash, index, txOut.amount.toLong, item.height)
        } yield Utxo(key, unspent)

        // Find all out points which are spent already and make sure unspents do not contain them
        unspents.filterNot(utxo => listedSpends contains utxo.item.outPoint)
      } getOrElse Nil
    }
  }

  // Each script has its own history and these come one by one: once any of them has a tx, its coins are spent even if their own histories do not have it yet
  lazy val listedSpends: Set[OutPoint] = historyTxids.toSeq.flatMap(txid => transactions.get(txid)).flatMap(_.txIn).map(_.outPoint).toSet

  lazy val dustOutpoints: Seq[Utxo] = unExcludedUtxos.filter(utxo => utxo.item.value.sat < 546.sat)

  // A user may spend these, except for those which are reserved for a while
  lazy val includedUtxos: Seq[Utxo] = unExcludedUtxos.filterNot(utxo => excludedOutPoints contains utxo.item.outPoint).filterNot(utxo => utxo.item.value.sat < 546.sat)

  lazy val utxos: Seq[Utxo] = includedUtxos.filterNot(isReserved)

  def isListed(txid: ByteVector32): Boolean = transactions.contains(txid) && historyTxids.contains(txid)

  // Whether histories of all our scripts which a tx takes coins from, or gives coins to, have this tx by now
  def isReflected(tx: Transaction): Boolean = {
    val spentOuts = tx.txIn.map(_.outPoint).flatMap(outPoint => transactions.get(outPoint.txid).flatMap(_.txOut lift outPoint.index.toInt))
    val ourScriptHashes = (spentOuts ++ tx.txOut).filter(txOut => isMine(txOut)).map(txOut => computeScriptHash(txOut.publicKeyScript)).toSet
    ourScriptHashes.forall(scriptHash => history.getOrElse(scriptHash, Nil).exists(_.txHash == tx.txid))
  }

  // A tx stops waiting once a network has it and our server lists it for each of our scripts: its coins are seen as spent then, and its change as a usual coin
  lazy val waitingTxs: List[SentTx] = sentTxs.filterNot(sent => sent.status == SentTx.SEEN && isListed(sent.tx.txid) && isReflected(sent.tx))

  def isWaiting(txid: ByteVector32): Boolean = waitingTxs.exists(_.tx.txid == txid)

  def isNotSeen(txid: ByteVector32): Boolean = sentTxs.exists(sent => sent.tx.txid == txid && sent.status == SentTx.NOT_SEEN)

  lazy val unconfirmedTxs: Iterable[Transaction] = (transactions ++ sentTxs.map(sent => sent.tx.txid -> sent.tx)).values.filterNot(proofs contains _.txid)

  // Given txs and all which can not be confirmed without them
  def withDescendants(txids: Set[ByteVector32]): Set[ByteVector32] = if (txids.isEmpty) txids else ElectrumWatcher.withDescendants(txids, unconfirmedTxs)

  // A later tx is meant to replace an earlier one which spends the same coins, and everything which depends on that one
  lazy val currentSentTxs: List[SentTx] = {
    val replaced = sentTxs.tails.collect { case sent :: later if later.exists(_ conflictsWith sent.tx) => sent.tx.txid }.toSet
    val dropped = withDescendants(replaced)
    sentTxs.filterNot(dropped contains _.tx.txid)
  }

  lazy val reservedOutPoints: Set[OutPoint] = waitingTxs.flatMap(_.spentOutPoints).toSet

  // Change can not be spent until a tx is seen, or if there is another tx on its way which replaces this one or a tx which this one depends on
  lazy val reservedTxids: Set[ByteVector32] = {
    val replaced = sentTxs.map(_.tx).filter(tx => waitingTxs.exists(_ conflictsWith tx)).map(_.txid).toSet
    withDescendants(replaced) ++ waitingTxs.map(_.tx.txid)
  }

  def isReserved(utxo: Utxo): Boolean = reservedOutPoints.contains(utxo.item.outPoint) || reservedTxids.contains(utxo.item.txHash)

  // This is ours no matter if a tx gets to a network or not, but it can not be spent yet
  // Change which another tx takes is not counted: what is left of it is change of that other tx
  lazy val waitingChange: Satoshi = {
    val spent = listedSpends ++ currentSentTxs.flatMap(_.spentOutPoints)
    val change = for (sent <- currentSentTxs if waitingTxs contains sent; (txOut, index) <- sent.tx.txOut.zipWithIndex if isMine(txOut) && !spent.contains(OutPoint(sent.tx, index))) yield txOut.amount
    change.sum
  }

  def withSentTx(tx: Transaction): ElectrumData =
    if (isWaiting(tx.txid)) copy(sentTxs = sentTxs.map(sent => if (sent.tx.txid == tx.txid && sent.status == SentTx.NOT_SEEN) sent.copy(status = SentTx.CHECKING) else sent))
    else copy(sentTxs = sentTxs :+ SentTx(tx))

  def withoutSentTx(txid: ByteVector32): ElectrumData = copy(sentTxs = sentTxs.filterNot(_.tx.txid == txid))

  def withSentTxStatus(txid: ByteVector32, status: Int): ElectrumData =
    copy(sentTxs = sentTxs.map(sent => if (sent.tx.txid == txid) sent.copy(status = status) else sent))

  def withSentTxServer(txid: ByteVector32, operator: String): ElectrumData =
    copy(sentTxs = sentTxs.map(sent => if (sent.tx.txid == txid) sent.copy(sentTo = sent.sentTo + operator) else sent))

  // A tx is done with once it is in a block, once a tx which has replaced it is seen, or once its coins are spent in a block by another tx
  // A tx which depends on a lost one can never be confirmed too, no matter if we have sent both of them
  def withoutSettledTxs: ElectrumData = if (sentTxs.isEmpty) me else {
    val minedSpends = transactions.values.filter(tx => proofs contains tx.txid).flatMap(_.txIn).map(_.outPoint).toSet
    val doubleSpent = unconfirmedTxs.filter(_.txIn.exists(minedSpends contains _.outPoint)).map(_.txid)

    val replaced = sentTxs.tails.collect {
      case sent :: later if !proofs.contains(sent.tx.txid) && later.exists(other => other.status == SentTx.SEEN && other.conflictsWith(sent.tx)) => sent.tx.txid
    }

    val lost = withDescendants(doubleSpent.toSet ++ replaced)
    val left = sentTxs.filterNot(sent => proofs.contains(sent.tx.txid) || lost.contains(sent.tx.txid))
    if (left.size == sentTxs.size) me else copy(sentTxs = left)
  }

  def spendsOurCoins(tx: Transaction): Boolean = tx.txIn.map(_.outPoint).exists { outPoint =>
    transactions.get(outPoint.txid).flatMap(_.txOut lift outPoint.index.toInt).exists(isMine)
  }

  // Remove status for each script hash for which we have pending requests, this will make us query script hash history for these script hashes again when we reconnect
  def reset: ElectrumData = copy(status = status -- pendingHistoryRequests, pendingHistoryRequests = Set.empty, pendingTransactionRequests = Set.empty, pendingHeadersRequests = Set.empty, lastReadyMessage = None)

  // Startup keeps only the last 1500 keys in memory; their count is not the next derivation index.
  def toPersistent: PersistentData = PersistentData(accountKeys.lastOption.map(_.path.lastChildNumber.toInt + 1).getOrElse(0),
    changeKeys.lastOption.map(_.path.lastChildNumber.toInt + 1).getOrElse(0), status, transactions, overriddenPendingTxids, history, proofs, pendingTransactions, excludedOutPoints, sentTxs)

  def wasConfirmed(item: TransactionHistoryItem): Boolean = item.height > 0 || proofs.contains(item.txHash)

  def hasUnconfirmedHistory(scriptHash: ByteVector32): Boolean = history.getOrElse(scriptHash, Nil).exists(item => !wasConfirmed(item))

  def isTxKnown(txid: ByteVector32): Boolean = transactions.contains(txid) || pendingTransactionRequests.contains(txid) || pendingTransactions.exists(_.txid == txid)

  lazy val historyTxids: Set[ByteVector32] = history.values.flatten.map(_.txHash).toSet

  // An unconfirmed tx which no up-to-date history lists is not in a server mempool anymore
  def isUnlisted(txid: ByteVector32): Boolean = pendingHistoryRequests.isEmpty && !proofs.contains(txid) && !historyTxids.contains(txid)

  def isMine(txIn: TxIn): Boolean = ewt.extractPubKeySpentFrom(txIn).map(ewt.writePublicKeyScriptHash).exists(publicScriptMap.contains)

  // A server can make up any tx which spends our coins, only a valid signature tells that an owner of our keys has made it
  // An input is checked if it spends our output or claims to do so, this is only possible once a parent tx is known
  def isForged(tx: Transaction): Boolean = tx.txIn.zipWithIndex.exists { case (txIn, inputIndex) =>
    transactions.get(txIn.outPoint.txid).map(_.txOut lift txIn.outPoint.index.toInt).exists {
      case Some(out) if isMine(out) || isMine(txIn) => !ElectrumWatcher.spendsOutput(tx, inputIndex, out.publicKeyScript, out.amount, ElectrumWatcher.LOOSE_SCRIPT_FLAGS)
      case outOpt => outOpt.isEmpty
    }
  }

  // An older version stored txs without a check of signatures. A history item stays, so a tx is asked for again if a server still lists it
  def withoutForgedTxs: ElectrumData = {
    val forgedTxids = transactions.values.filter(tx => !proofs.contains(tx.txid) && isForged(tx)).map(_.txid)
    if (forgedTxids.isEmpty) me else copy(transactions = transactions -- forgedTxids).withOverridingTxids
  }

  def timestamp(txid: ByteVector32, headerDb: HeaderDb): Long = {
    val blockHeight = proofs.get(txid).map(_.blockHeight).getOrElse(default = 0)
    val stampOpt = blockchain.getHeader(blockHeight) orElse headerDb.getHeader(blockHeight)
    stampOpt.map(_.time * 1000L).getOrElse(System.currentTimeMillis)
  }

  def depth(txid: ByteVector32): Int = proofs.get(txid).map(_.blockHeight).map(computeDepth).getOrElse(0)

  def computeDepth(txHeight: Int): Int = if (txHeight <= 0L) 0 else blockchain.height - txHeight + 1

  def isMine(txOut: TxOut): Boolean = publicScriptMap.contains(txOut.publicKeyScript)

  lazy val balance: Satoshi = utxos.foldLeft(0L.sat)(_ + _.item.value.sat)

  def transactionReceived(tx: Transaction, feeOpt: Option[Satoshi], received: Satoshi, sent: Satoshi, xPub: ExtendedPublicKey, headerDb: HeaderDb): TransactionReceived = {
    val walletAddresses = tx.txOut.filter(isMine).map(_.publicKeyScript).flatMap(publicScriptMap.get).map(ewt.textAddress).toList
    TransactionReceived(tx, depth(tx.txid), timestamp(tx.txid, headerDb), received, sent, walletAddresses, xPub, feeOpt)
  }

  def computeTransactionDelta(tx: Transaction): Option[TransactionDelta] = {
    // Computes the effect of this transaction on the wallet
    val ourInputs = tx.txIn.filter(isMine)

    for (txIn <- ourInputs) {
      // Can only be computed if all our inputs have parents
      val hasParent = transactions.contains(txIn.outPoint.txid)
      if (!hasParent) return None
    }

    val spentUtxos = ourInputs.map { txIn =>
      // This may be needed for FBF and it's a good place to create these UTXOs
      // we create simulated as-if yet unused UTXOs to be reused in RBF transaction
      val TxOut(amount, publicKeyScript) = transactions(txIn.outPoint.txid).txOut(txIn.outPoint.index.toInt)
      val item = UnspentItem(txIn.outPoint.txid, txIn.outPoint.index.toInt, amount.toLong, height = 0)
      Utxo(key = publicScriptMap(publicKeyScript), item)
    }

    val mineSent = spentUtxos.map(_.item.value.sat).sum
    val mineReceived = tx.txOut.filter(isMine).map(_.amount).sum
    val totalReceived = tx.txOut.map(_.amount).sum

    if (ourInputs.size != tx.txIn.size) TransactionDelta(spentUtxos, None, mineReceived, mineSent).asSome
    else TransactionDelta(spentUtxos, Some(mineSent - totalReceived), mineReceived, mineSent).asSome
  }

  // Outputs of a replaced tx get signed again, so it must be a tx which we have signed ourselves
  def rbfBump(bump: RBFBump, dustLimit: Satoshi): RBFResponse = if (isForged(bump.tx)) RBFResponse(FORGED_TX.asLeft) else {
    val tx1 = bump.tx.copy(txOut = bump.tx.txOut.filterNot(isMine), txIn = Nil)

    // Coins which are reserved for a while are still coins: if there are any then a fee must not be taken from what a recipient gets
    val hasOtherCoins = includedUtxos.exists(utxo => !bump.tx.txIn.exists(_.outPoint == utxo.item.outPoint))

    computeTransactionDelta(bump.tx) map {
      case delta if delta.feeOpt.isDefined && bump.tx.txOut.size == 1 && tx1.txOut.nonEmpty && !hasOtherCoins =>
        rbfReroute(tx1.txOut.head.publicKeyScript, delta.spentUtxos, bump.feeRatePerKw, dustLimit, bump.sequenceFlag)

      case delta if delta.feeOpt.isDefined =>
        val leftUtxos = utxos.filterNot(_.item.txHash == bump.tx.txid)
        completeTransaction(tx1, bump.feeRatePerKw, dustLimit, bump.sequenceFlag, leftUtxos, delta.spentUtxos) match {
          case Success(response) => RBFResponse(response.asRight)
          case _ => RBFResponse(GENERATION_FAIL.asLeft)
        }

      case _ => RBFResponse(FOREIGN_INPUTS.asLeft)
    } getOrElse RBFResponse(PARENTS_MISSING.asLeft)
  }

  def rbfReroute(reroute: RBFReroute, dustLimit: Satoshi): RBFResponse = if (isForged(reroute.tx)) RBFResponse(FORGED_TX.asLeft) else computeTransactionDelta(reroute.tx) map { delta =>
    rbfReroute(reroute.publicKeyScript, delta.spentUtxos, reroute.feeRatePerKw, dustLimit, reroute.sequenceFlag)
  } getOrElse RBFResponse(PARENTS_MISSING.asLeft)

  def rbfReroute(publicKeyScript: ByteVector, spentUtxos: Seq[Utxo], feeRatePerKw: FeeratePerKw, dustLimit: Satoshi, sequenceFlag: Long): RBFResponse = {
    spendAll(publicKeyScript, strictPubKeyScriptsToAmount = Map.empty, usableInUtxos = spentUtxos, extraOutUtxos = Nil, feeRatePerKw, dustLimit, sequenceFlag) match {
      case Success(response) => RBFResponse(response.asRight)
      case _ => RBFResponse(GENERATION_FAIL.asLeft)
    }
  }

  private def feeForVirtualSize(weight: Int, feeRatePerKw: FeeratePerKw): Satoshi = {
    require(weight >= 0, s"weight must be non-negative, got=$weight")
    val feeratePerKwSat = BigInt(feeRatePerKw.toLong)
    require(feeratePerKwSat >= 0, s"feerate must be non-negative, got=$feeRatePerKw")

    val vsize = (BigInt(weight) + 3) / 4
    val feeSat = (vsize * feeratePerKwSat + 249) / 250

    require(feeSat <= Long.MaxValue, s"fee overflow for weight=$weight and feerate=$feeRatePerKw")
    Satoshi(feeSat.toLong)
  }

  def completeTransaction(tx: Transaction, feeRatePerKw: FeeratePerKw,
                          dustLimit: Satoshi, sequenceFlag: Long, usableInUtxos: Seq[Utxo],
                          mustUseUtxos: Seq[Utxo] = Nil): Try[CompleteTransactionResponse] = Try {

    def computeFee(candidates: Seq[Utxo], change: TxOutOption) = {
      val tx1 = ewt.setUtxosWithDummySig(usableUtxos = candidates, tx, sequenceFlag)
      val weight = change.map(tx1.addOutput).getOrElse(tx1).weight(Protocol.PROTOCOL_VERSION)
      feeForVirtualSize(weight, feeRatePerKw)
    }

    val amountToSend = tx.txOut.map(_.amount).sum
    val changeKey = firstUnusedChangeKeys.headOption.getOrElse(changeKeys.head)
    val changeScript = ewt.computePublicKeyScript(changeKey.publicKey)
    val changeTxOut = TxOut(Satoshi(0L), changeScript)

    require(tx.txIn.isEmpty, "Cannot complete a tx that already has inputs")
    require(amountToSend > dustLimit, "Amount to send is below dust limit")

    @tailrec
    def loop(current: Seq[Utxo], remaining: Seq[Utxo] = Nil): (Seq[Utxo], TxOutOption) = current.map(_.item.value).sum.sat match {
      case total if total - computeFee(current, None) < amountToSend && remaining.isEmpty => throw new RuntimeException("Insufficient funds")
      case total if total - computeFee(current, None) < amountToSend => loop(remaining.head +: current, remaining.tail)

      case total if total - computeFee(current, None) <= amountToSend + dustLimit => (current, None)
      case total if total - computeFee(current, changeTxOut.asSome) <= amountToSend + dustLimit && remaining.isEmpty => (current, None)
      case total if total - computeFee(current, changeTxOut.asSome) <= amountToSend + dustLimit => loop(remaining.head +: current, remaining.tail)
      case total => (current, changeTxOut.copy(amount = total - computeFee(current, changeTxOut.asSome) - amountToSend).asSome)
    }

    val usable = usableInUtxos.sortBy(_.item.value)
    val (selected, changeOpt) = loop(current = mustUseUtxos, usable)
    val txWithInputs = ewt.setUtxosWithDummySig(selected, tx, sequenceFlag)
    val txWithChange = changeOpt.map(txWithInputs.addOutput).getOrElse(txWithInputs)

    val tx3 = ewt.signTransaction(usableInUtxos ++ mustUseUtxos, txWithChange)
    val computedFee = selected.map(_.item.value).sum.sat - tx3.txOut.map(_.amount).sum
    CompleteTransactionResponse(pubKeyScriptToAmount = Map.empty, me, tx3, computedFee)
  }

  def spendAll(restPubKeyScript: ByteVector, strictPubKeyScriptsToAmount: Map[ByteVector, Satoshi],
               usableInUtxos: Seq[Utxo], extraOutUtxos: List[TxOut], feeRatePerKw: FeeratePerKw,
               dustLimit: Satoshi, sequenceFlag: Long): Try[SendAllResponse] = Try {

    val strictTxOuts = for (Tuple2(pubKeyScript, amount) <- strictPubKeyScriptsToAmount) yield TxOut(amount, pubKeyScript)
    val restTxOut = TxOut(amount = usableInUtxos.map(_.item.value.sat).sum - strictTxOuts.map(_.amount).sum - extraOutUtxos.map(_.amount).sum, restPubKeyScript)
    val tx1 = ewt.setUtxosWithDummySig(usableInUtxos, Transaction(version = 2, Nil, restTxOut :: strictTxOuts.toList ::: extraOutUtxos, lockTime = 0), sequenceFlag)

    val fee = feeForVirtualSize(weight = tx1.weight(Protocol.PROTOCOL_VERSION), feeRatePerKw = feeRatePerKw)
    require(restTxOut.amount - fee > dustLimit, "Resulting tx amount to send is below dust limit")

    val restTxOut1 = TxOut(restTxOut.amount - fee, restPubKeyScript)
    val tx2 = tx1.copy(txOut = restTxOut1 :: strictTxOuts.toList ::: extraOutUtxos)
    val allPubKeyScriptsToAmount = strictPubKeyScriptsToAmount.updated(restPubKeyScript, restTxOut1.amount)
    SendAllResponse(allPubKeyScriptsToAmount, me, ewt.signTransaction(usableInUtxos, tx2), fee)
  }

  def withOverridingTxids: ElectrumData = {
    def changeKeyDepth(tx: Transaction) = tx.txOut.map(_.publicKeyScript).flatMap(publicScriptChangeMap.get).map(_.path.lastChildNumber).headOption.getOrElse(Long.MinValue)
    // A confirmed tx wins, then a tx which a server still lists (only one of conflicting txs can be in mempool), then a tx with a later change key
    def rank(tx: Transaction) = (proofs contains tx.txid, historyTxids contains tx.txid, changeKeyDepth(tx))
    def computeOverride(txs: Iterable[Transaction] = Nil) = Stream.continually(txs maxBy rank) zip txs collect { case (latterTx, formerTx) if latterTx != formerTx => formerTx.txid -> latterTx.txid }
    val overrides = transactions.values.map(Stream continually _).flatMap(txStream => txStream.head.txIn zip txStream).groupBy(_._1.outPoint).values.map(_.secondItems).flatMap(computeOverride)
    copy(overriddenPendingTxids = overrides.toMap)
  }
}

case class PersistentData(accountKeysCount: Int, changeKeysCount: Int, status: Map[ByteVector32, String] = Map.empty,
                          transactions: Map[ByteVector32, Transaction] = Map.empty, overriddenPendingTxids: Map[ByteVector32, ByteVector32] = Map.empty,
                          history: Map[ByteVector32, TxHistoryItemList] = Map.empty, proofs: Map[ByteVector32, GetMerkleResponse] = Map.empty,
                          pendingTransactions: List[Transaction] = Nil, excludedOutPoints: List[OutPoint] = Nil, sentTxs: List[SentTx] = Nil)
