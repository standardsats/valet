package fr.acinq.eclair

import akka.actor.{Actor, ActorRef, ActorSystem, Props, Terminated}
import fr.acinq.bitcoin.DeterministicWallet.{derivePublicKey, generate}
import fr.acinq.bitcoin._
import fr.acinq.eclair.blockchain.EclairWallet
import fr.acinq.eclair.blockchain.bitcoind.rpc.{Error, JsonRPCRequest, JsonRPCResponse}
import fr.acinq.eclair.blockchain.electrum.ElectrumClient._
import fr.acinq.eclair.blockchain.electrum.ElectrumClientPool.{Connection, Connections, ElectrumServerAddress, GetConnections}
import fr.acinq.eclair.blockchain.electrum.ElectrumWallet.{FORGED_TX, TransactionReceived}
import fr.acinq.eclair.blockchain.electrum._
import fr.acinq.eclair.blockchain.electrum.db.sqlite.SqliteWalletDb.persistentDataCodec
import fr.acinq.eclair.blockchain.electrum.db.{CompleteChainWalletInfo, HeaderDb, SigningWallet, WalletDb}
import fr.acinq.eclair.blockchain.fee.FeeratePerKw
import org.json4s.JsonAST._
import org.junit.Assert.{assertEquals, assertFalse, assertTrue}
import org.junit.Test
import scodec.bits.ByteVector

import java.net.InetSocketAddress
import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}
import scala.concurrent.duration._
import scala.concurrent.{Await, Future}
import scala.util.Try

// An Electrum server gets a tx which a user sends, keeps it, and lists a tx of its own instead. That tx spends the same coins, but pays to
// an attacker. Its signature is not valid, so it can never be confirmed, but a fee bump of it would be signed by a wallet and could be.
// This was used against users of Electrum: https://github.com/spesmilo/electrum/security/advisories/GHSA-6jp4-8v48-cc5v
class ForgedTxSpec {
  val regtestHash: ByteVector32 = Block.RegtestGenesisBlock.hash
  val ewt: ElectrumWalletType = ElectrumWalletType.makeSigningType(EclairWallet.BIP84, generate(ByteVector.fill(32)(7)), regtestHash)

  val recipient: ByteVector = Script.write(Script.pay2wpkh(Crypto.PrivateKey(ByteVector32(ByteVector.fill(32)(1))).publicKey))
  val attacker: ByteVector = Script.write(Script.pay2wpkh(Crypto.PrivateKey(ByteVector32(ByteVector.fill(32)(2))).publicKey))

  val normalRate: FeeratePerKw = FeeratePerKw(Satoshi(2500L))
  val bumpedRate: FeeratePerKw = FeeratePerKw(Satoshi(5000L))

  // Coins of a user: a confirmed tx which pays to the first address of a wallet
  val walletScript: ByteVector = ewt.writePublicKeyScriptHash(derivePublicKey(ewt.accountMaster, 0L).publicKey)
  val fundingTx: Transaction = Transaction(version = 2, txIn = TxIn(OutPoint(ByteVector32.One, 0), ByteVector.empty, 0L) :: Nil, txOut = TxOut(Satoshi(200000L), walletScript) :: Nil, lockTime = 0L)

  // Regtest proof of work is easy, about two tries for each header
  def mine(parent: BlockHeader, merkleRoot: ByteVector32): BlockHeader = {
    val template = BlockHeader(version = 4, hashPreviousBlock = parent.hash, hashMerkleRoot = merkleRoot, time = parent.time + 600L, bits = parent.bits, nonce = 0)
    Iterator.from(0).map(nonce => template.copy(nonce = nonce)).find(BlockHeader.checkProofOfWork).get
  }

  // A funding tx is the only tx of a block at height 1, so its hash is a merkle root of that block
  val header1: BlockHeader = mine(Block.RegtestGenesisBlock.header, fundingTx.hash)
  val chain: Blockchain = Blockchain.addHeaders(Blockchain.fromGenesisBlock(regtestHash, Block.RegtestGenesisBlock.header), 1, header1 :: Nil)

  type OnBroadcast = Transaction => Transaction

  // Everything stays as it was in a tx of a user, including a signature, except that a recipient is replaced
  val replaceRecipient: OnBroadcast = tx => tx.copy(txOut = tx.txOut.map {
    case out if out.publicKeyScript == recipient => out.copy(publicKeyScript = attacker)
    case out => out
  })

  // Lists given txs with their heights, a tx which a user sends is listed as `onBroadcast` makes it
  case class Listing(txs: Vector[(Transaction, Int)] = Vector(fundingTx -> 1), onBroadcast: OnBroadcast = identity, height: Int = 0) {
    def history(scriptHash: ByteVector32): Vector[(Transaction, Int)] = {
      val outputs = for ((tx, _) <- txs; (out, idx) <- tx.txOut.zipWithIndex if computeScriptHash(out.publicKeyScript) == scriptHash) yield OutPoint(tx, idx)
      txs.filter { case (tx, _) => outputs.exists(_.txid == tx.txid) || tx.txIn.exists(outputs contains _.outPoint) }
    }

    def status(scriptHash: ByteVector32): Option[String] = history(scriptHash).map { case (tx, height) => s"${tx.txid.toHex}:$height:" }.mkString match {
      case items if items.nonEmpty => Some(Crypto.sha256(ByteVector view items.getBytes).toHex)
      case _ => None
    }

    // Only one of txs which spend the same coins can be in mempool, so the last one replaces the others
    def withSent(tx: Transaction): Listing = {
      val tx1 = onBroadcast(tx)
      val left = txs.filterNot { case (other, _) => other.txIn.map(_.outPoint).exists(tx1.txIn.map(_.outPoint).contains) }
      copy(txs = left :+ (tx1 -> height))
    }
  }

  val noSuchTx: Error = Error(code = 1, "No such mempool or blockchain transaction")

  // Its answers are JSON of Electrum protocol which is read by an app itself, so all checks which an app does there are done here too
  class Server(var listing: Listing) extends Actor {
    var subscriptions: Map[ByteVector32, ActorRef] = Map.empty

    def result(request: JsonRPCRequest): JValue = (request.method, request.params.map(_.toString)) match {
      case ("blockchain.scripthash.subscribe", Seq(scriptHash)) => listing.status(ByteVector32 fromValidHex scriptHash).map(JString.apply).getOrElse(JNull)
      case ("blockchain.transaction.get", Seq(txid)) => listing.txs.collectFirst { case (tx, _) if tx.txid.toHex == txid => JString(tx.toString) }.getOrElse(JNothing)
      case ("blockchain.transaction.get_merkle", Seq(_, height)) => JObject("merkle" -> JArray(Nil), "block_height" -> JInt(height.toInt), "pos" -> JInt(0))
      case ("blockchain.scripthash.get_history", Seq(scriptHash)) =>
        val items = for ((tx, height) <- listing.history(ByteVector32 fromValidHex scriptHash)) yield JObject("tx_hash" -> JString(tx.txid.toHex), "height" -> JInt(height))
        JArray(items.toList)
      case ("blockchain.transaction.broadcast", Seq(hex)) =>
        // A user is always told that a tx is sent
        JString(Transaction.read(hex).txid.toHex)
    }

    def respond(request: Request): Response = result(makeRequest(request, "0")) match {
      case JNothing => parseJsonResponse(request, JsonRPCResponse(JNull, Some(noSuchTx), "0"))
      case value => parseJsonResponse(request, JsonRPCResponse(value, None, "0"))
    }

    def receive: Receive = {
      case request: ScriptHashSubscription =>
        subscriptions += request.scriptHash -> request.actor
        sender ! respond(request)

      case request @ BroadcastTransaction(tx) =>
        broadcasted put tx
        sender ! respond(request)

        val before = listing
        listing = listing withSent tx
        for ((scriptHash, subscriber) <- subscriptions if before.status(scriptHash) != listing.status(scriptHash)) subscriber ! respond(ScriptHashSubscription(scriptHash, subscriber))

      case request: Request => sender ! respond(request)
    }
  }

  // Goes to a next server once a wallet disconnects from a current one. A wallet knows about one server only, so it has nobody else to ask about its tx
  class Pool(listings: List[Listing]) extends Actor {
    var wallets: Set[ActorRef] = Set.empty

    def connected(left: List[Listing]): Receive = {
      val server = context watch context.actorOf(Props(new Server(left.head)))

      {
        case AddStatusListener(wallet) => wallets += wallet
        case request: Request => server forward request
        case GetConnections(ctx) => sender ! Connections(Some(Connection(server, serverAddress)), Nil, Set(serverAddress), ctx)
        case Terminated(_) =>
          context become connected(left.tail)
          for (wallet <- wallets; message <- Seq(ElectrumDisconnected, chain)) wallet ! message
          disconnected put left.head
      }
    }

    def receive: Receive = connected(listings)
  }

  val serverAddress: ElectrumServerAddress = ElectrumServerAddress(InetSocketAddress.createUnresolved("test.invalid", 50001), SSL.DECIDE)
  val fastCheck: BroadcastCheck.Timing = BroadcastCheck.Timing(lookups = Seq(50.millis, 300.millis), answer = 500.millis, lastAnswer = 200.millis)

  val disconnected = new LinkedBlockingQueue[Listing]
  val broadcasted = new LinkedBlockingQueue[Transaction]
  val received = new LinkedBlockingQueue[TransactionReceived]

  object NoHeaders extends HeaderDb {
    def addHeaders(headers: Seq[BlockHeader], startHeight: Int): Unit = ()
    def getHeader(height: Int): Option[BlockHeader] = None
    def getHeader(blockHash: ByteVector32): Option[HeightAndHeader] = None
    def getHeaders(startHeight: Int, maxCount: Int): Seq[BlockHeader] = Nil
    def getTip: Option[HeightAndHeader] = None
    def removeAllHeaders: Unit = ()
  }

  object NoWallets extends WalletDb {
    def remove(pub: Crypto.PublicKey): Unit = ()
    def addChainWallet(info: CompleteChainWalletInfo, data: ByteVector, pub: Crypto.PublicKey): Unit = ()
    def persist(data: PersistentData, lastBalance: Satoshi, pub: Crypto.PublicKey): Unit = ()
    def updateLabel(label: String, pub: Crypto.PublicKey): Unit = ()
    def listWallets: Iterable[CompleteChainWalletInfo] = Nil
  }

  def await[T](future: Future[T]): T = Await.result(future, 10.seconds)

  def nextReceived: TransactionReceived = received.poll(10, TimeUnit.SECONDS)

  val params: WalletParameters = WalletParameters(NoHeaders, NoWallets, txDb = null, dustLimit = Satoshi(546L))

  // A wallet as an app has it, it is not connected yet
  def withStoredWallet(stored: PersistentData, listings: Listing*)(test: ElectrumEclairWallet => Unit): Unit = {
    val system = ActorSystem("forged-tx-test")
    // There may be something left from a previous wallet
    for (events <- Seq(received, broadcasted, disconnected)) events.clear()

    try {
      system.eventStream.subscribe(system.actorOf(Props(new Actor { def receive: Receive = { case event: TransactionReceived => received put event } })), classOf[TransactionReceived])
      val chainSync = system.actorOf(Props(new Actor { def receive: Receive = { case _ => () } }))
      val pool = system.actorOf(Props(new Pool(listings.toList)))

      val walletRef = system.actorOf(Props(new ElectrumWallet(pool, chainSync, params, ewt) { override def checkTiming: BroadcastCheck.Timing = fastCheck }))
      val info = CompleteChainWalletInfo(SigningWallet(EclairWallet.BIP84, isRemovable = false), ByteVector.empty, Satoshi(0L), label = "test", isCoinControlOn = false)
      walletRef ! persistentDataCodec.encode(stored).require.toByteVector
      test(ElectrumEclairWallet(walletRef, ewt, info))
    } finally {
      system.shutdown()
      system.awaitTermination(10.seconds)
    }
  }

  // A new wallet which is connected to a first of given servers and has seen coins of a user
  def withWallet(listings: Listing*)(test: ElectrumEclairWallet => Unit): Unit = withStoredWallet(params.emptyPersistentData, listings:_*) { wallet =>
    wallet.walletRef ! chain
    assertEquals(fundingTx, nextReceived.tx)
    assertEquals(Satoshi(200000L), await(wallet.getData).data.balance)
    test(wallet)
  }

  def send(wallet: ElectrumEclairWallet, amount: Satoshi): Transaction = {
    val tx = await(wallet.makeTx(recipient, amount, Map.empty, normalRate)).tx
    assertTrue(await(wallet broadcast tx))
    assertEquals(tx, broadcasted.poll(10, TimeUnit.SECONDS))
    assertTrue(isValid(tx))
    tx
  }

  def isValid(tx: Transaction): Boolean = Try(Transaction.correctlySpends(tx, fundingTx :: Nil, ScriptFlags.STANDARD_SCRIPT_VERIFY_FLAGS)).isSuccess

  def paidTo(script: ByteVector, tx: Transaction): Satoshi = tx.txOut.filter(_.publicKeyScript == script).map(_.amount).sum

  // The same conditions which HubActivity has for a button to boost a tx: it is an outgoing one, it signals RBF, it is neither confirmed nor double-spent
  def canBeBoosted(wallet: ElectrumEclairWallet, event: TransactionReceived): Boolean = {
    val check = await(wallet doubleSpent event.tx)
    val signalsRBF = event.tx.txIn.forall(_.sequence <= EclairWallet.OPT_IN_FULL_RBF)
    event.sent > event.received + event.feeOpt.get && signalsRBF && check.depth < 1 && !check.isDoubleSpent
  }

  // A wallet does not have a forged tx, does not take it as one which spends its coins, and does not sign anything instead of it
  def assertRejected(wallet: ElectrumEclairWallet, forged: Transaction, sent: Option[Transaction] = None): Unit = {
    val data = await(wallet.getData).data
    assertEquals(Map(fundingTx.txid -> fundingTx), data.transactions)
    assertEquals(Satoshi(200000L), data.unExcludedUtxos.map(utxo => Satoshi(utxo.item.value)).sum)
    // What a user has sent is kept, and its coins are not used for anything else until this tx is seen
    assertEquals(sent.toList, data.sentTxs.map(_.tx))
    assertEquals(if (sent.isEmpty) Satoshi(200000L) else Satoshi(0L), data.balance)
    // Only a tx of a user is shown
    assertTrue(received.toArray(Array.empty[TransactionReceived]).forall(event => sent contains event.tx))

    assertTrue(await(wallet doubleSpent forged).isDoubleSpent)
    assertEquals(Left(FORGED_TX), await(wallet.makeRBFBump(forged, bumpedRate)).result)
    assertEquals(Left(FORGED_TX), await(wallet.makeRBFReroute(forged, bumpedRate, walletScript)).result)
  }

  // What happens once a user boosts a tx, returns a tx which a server gets
  def boost(wallet: ElectrumEclairWallet, tx: Transaction): Transaction = {
    val bumped = await(wallet.makeRBFBump(tx, bumpedRate)).result.right.get.tx
    assertTrue(await(wallet broadcast bumped))
    assertEquals(bumped, broadcasted.poll(10, TimeUnit.SECONDS))
    bumped
  }

  // Coins of a wallet of a given type and a tx which spends them as this wallet makes it
  def spend(tag: String, amount: Satoshi): (ElectrumData, Transaction) = {
    val ewt = ElectrumWalletType.makeSigningType(tag, generate(ByteVector.fill(32)(7)), regtestHash)
    val (accountKey, changeKey) = (derivePublicKey(ewt.accountMaster, 0L), derivePublicKey(ewt.changeMaster, 0L))
    val parent = fundingTx.copy(txOut = TxOut(Satoshi(200000L), ewt.writePublicKeyScriptHash(accountKey.publicKey)) :: Nil)
    val history = Map(computeScriptHash(parent.txOut.head.publicKeyScript) -> List(TransactionHistoryItem(1, parent.txid)))
    val data = ElectrumData(ewt, chain, Vector(accountKey), Vector(changeKey), Nil, Map.empty, Map(parent.txid -> parent), Map.empty, history, Map.empty)

    val draft = Transaction(version = 2, txIn = Nil, txOut = TxOut(amount, recipient) :: Nil, lockTime = 0L)
    data -> data.completeTransaction(draft, normalRate, Satoshi(546L), EclairWallet.OPT_IN_FULL_RBF, data.utxos).get.tx
  }

  def withInput(tx: Transaction)(change: TxIn => TxIn): Transaction = tx.copy(txIn = tx.txIn map change)

  @Test
  def boostedTxPaysToRecipient: Unit = withWallet(Listing()) { wallet =>
    val sent = send(wallet, Satoshi(150000L))
    val event = nextReceived
    assertEquals(sent, event.tx)
    assertTrue(canBeBoosted(wallet, event))

    val bumped = boost(wallet, event.tx)
    assertTrue(isValid(bumped))
    assertEquals(Satoshi(150000L), paidTo(recipient, bumped))
  }

  // A server did not give a tx to anyone, so a user sends the very same tx through a next server
  def sendAgain(wallet: ElectrumEclairWallet, tx: Transaction): Unit = {
    val deadline = System.currentTimeMillis + 10000L
    while (!await(wallet.getData).data.sentTxs.exists(_.status == SentTx.NOT_SEEN) && System.currentTimeMillis < deadline) Thread sleep 20L
    received.clear()
    assertTrue(await(wallet broadcast tx))
    assertEquals(tx, broadcasted.poll(10, TimeUnit.SECONDS))
  }

  // Part of a balance and all of it are boosted in different ways. A server may also say that its tx is confirmed already
  @Test
  def forgedTxIsRejected: Unit = for (amount <- Seq(150000L, 200000L); height <- Seq(0, 1)) {
    withWallet(Listing(onBroadcast = replaceRecipient, height = height), Listing()) { wallet =>
      val sent = send(wallet, Satoshi(amount))
      val caught = disconnected.poll(10, TimeUnit.SECONDS)
      assertEquals(height, caught.height)
      assertRejected(wallet, replaceRecipient(sent), Some(sent))

      // A real tx can be sent through a next server, and is boosted as before
      sendAgain(wallet, sent)
      val event = nextReceived
      assertEquals(sent, event.tx)
      assertTrue(canBeBoosted(wallet, event))

      val bumped = boost(wallet, event.tx)
      assertTrue(isValid(bumped))
      assertEquals(Satoshi(0L), paidTo(attacker, bumped))
      assertTrue(paidTo(recipient, bumped) >= Satoshi(math.min(amount, 195000L)))
    }
  }

  // An older version stored a forged tx: it goes away at a start, and does not come back if a server lists it still
  @Test
  def storedForgedTxIsRemoved: Unit = {
    val forged = replaceRecipient(spend(EclairWallet.BIP84, Satoshi(150000L))._2)
    val listing = Listing(txs = Vector(fundingTx -> 1, forged -> 0))
    val scriptHash = computeScriptHash(walletScript)

    val stored = params.emptyPersistentData.copy(status = Map(scriptHash -> listing.status(scriptHash).get), transactions = Map(fundingTx.txid -> fundingTx, forged.txid -> forged),
      history = Map(scriptHash -> listing.history(scriptHash).map { case (tx, height) => TransactionHistoryItem(height, tx.txid) }.toList),
      proofs = Map(fundingTx.txid -> GetMerkleResponse(fundingTx.txid, Nil, 1, 0, None)))

    withStoredWallet(stored, listing, Listing()) { wallet =>
      assertRejected(wallet, forged)
      wallet.walletRef ! chain
      assertEquals(listing, disconnected.poll(10, TimeUnit.SECONDS))
      assertRejected(wallet, forged)
    }
  }

  // A server gives a forged tx before its parent, so it can not be checked right away
  @Test
  def forgedTxIsRejectedOnceItsParentIsKnown: Unit = withStoredWallet(params.emptyPersistentData, Listing(txs = Vector.empty)) { wallet =>
    val forged = replaceRecipient(spend(EclairWallet.BIP84, Satoshi(150000L))._2)
    wallet.walletRef ! chain
    wallet.walletRef ! GetTransactionResponse(forged, None)
    assertEquals(List(forged), await(wallet.getData).data.pendingTransactions)

    wallet.walletRef ! GetTransactionResponse(fundingTx, None)
    assertEquals(fundingTx, nextReceived.tx)
    val data = await(wallet.getData).data
    assertEquals(Map(fundingTx.txid -> fundingTx), data.transactions)
    assertEquals(Nil, data.pendingTransactions)
    assertTrue(received.isEmpty)
  }

  @Test
  def onlyValidSignatureMakesTxOurs: Unit = for (tag <- Seq(EclairWallet.BIP32, EclairWallet.BIP44, EclairWallet.BIP49, EclairWallet.BIP84)) {
    val (data, sent) = spend(tag, Satoshi(150000L))
    assertFalse(tag, data.isForged(sent))

    assertTrue(tag, data isForged replaceRecipient(sent))
    assertTrue(tag, data isForged sent.copy(txOut = sent.txOut.reverse))
    // A server leaves our key out, so an input does not look like ours
    assertTrue(tag, data isForged withInput(sent)(_.copy(signatureScript = ByteVector.empty, witness = ScriptWitness.empty)))
    // There is no such output in a parent tx
    assertTrue(tag, data isForged withInput(sent)(txIn => txIn.copy(outPoint = txIn.outPoint.copy(index = 1L))))
    assertTrue(tag, data isForged withInput(sent)(txIn => txIn.copy(outPoint = txIn.outPoint.copy(index = 0xffffffffL))))
  }

  @Test
  def txWhichDoesNotSpendOurCoinsIsNotChecked: Unit = {
    val (data, sent) = spend(EclairWallet.BIP84, Satoshi(150000L))
    val recipientOutput = OutPoint(sent, sent.txOut.indexWhere(_.publicKeyScript == recipient))
    val incoming = Transaction(version = 2, txIn = TxIn(recipientOutput, ByteVector.empty, 0L) :: Nil, txOut = TxOut(Satoshi(100000L), walletScript) :: Nil, lockTime = 0L)
    assertFalse(data isForged incoming)
    assertFalse(data.copy(transactions = data.transactions.updated(sent.txid, sent)) isForged incoming)
  }

  // This was allowed before BIP66: such a tx may be in a chain, a wallet would never sync if it took it as a forged one
  @Test
  def oldTxWithLooseSignatureEncodingIsNotForged: Unit = {
    val (data, sent) = spend(EclairWallet.BIP44, Satoshi(150000L))
    val parentOut = data.transactions.values.head.txOut.head

    val loose = withInput(sent) { txIn =>
      val OP_PUSHDATA(sig, _) :: OP_PUSHDATA(key, _) :: Nil = Script.parse(txIn.signatureScript)
      // Format is 0x30 [total-length] 0x02 [R-length] [R] and so on, a zero byte is put before R where it is not needed
      val sig1 = ByteVector(0x30, sig(1) + 1, 0x02, sig(3) + 1, 0x00) ++ sig.drop(4)
      txIn.copy(signatureScript = Script.write(OP_PUSHDATA(sig1) :: OP_PUSHDATA(key) :: Nil))
    }

    assertTrue(ElectrumWatcher.spendsOutput(sent, 0, parentOut.publicKeyScript, parentOut.amount))
    assertFalse(ElectrumWatcher.spendsOutput(loose, 0, parentOut.publicKeyScript, parentOut.amount))
    assertFalse(data isForged loose)
    assertTrue(data isForged replaceRecipient(loose))
  }
}
