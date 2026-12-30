package fr.acinq.eclair

import akka.actor.{Actor, ActorRef, ActorSystem, Props}
import akka.pattern.ask
import akka.util.Timeout
import fr.acinq.bitcoin.DeterministicWallet.derivePublicKey
import fr.acinq.bitcoin._
import fr.acinq.eclair.TestElectrumNetwork._
import fr.acinq.eclair.blockchain.electrum.ElectrumClient.{AddStatusListener, ElectrumReady, GetMerkleResponse, computeScriptHash}
import fr.acinq.eclair.blockchain.electrum.ElectrumClientPool.{Connections, GetConnections, InitConnect}
import fr.acinq.eclair.blockchain.electrum.ElectrumWallet.{TransactionNotSeen, TransactionReceived, TransactionRejected, WalletReady}
import fr.acinq.eclair.blockchain.electrum._
import fr.acinq.eclair.blockchain.electrum.db.sqlite.SqliteWalletDb.{persistentDataCodec, sentTxsCodec}
import fr.acinq.eclair.blockchain.electrum.db.{CompleteChainWalletInfo, SigningWallet, WalletDb}
import fr.acinq.eclair.blockchain.{BroadcastResult, EclairWallet}
import immortan.sqlite.SQLiteLog
import immortan.{ClearnetConnectionProvider, LNParams}
import org.junit.Assert._
import org.junit.Test
import scodec.bits.ByteVector

import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}
import java.util.concurrent.atomic.{AtomicLong, AtomicReference}
import scala.collection.JavaConverters._
import scala.concurrent.duration._
import scala.util.Try

// A real wallet, a real pool of clients and servers which it is connected to over TCP
class SentTxSpec {
  val base = new ForgedTxSpec
  import base.{await, bumpedRate, ewt, normalRate, recipient, regtestHash}

  // Two confirmed coins of a user
  def ownScript(id: Long): ByteVector = ewt.writePublicKeyScriptHash(derivePublicKey(ewt.accountMaster, id).publicKey)
  val fundingTx: Transaction = Transaction(version = 2, txIn = TxIn(OutPoint(ByteVector32.One, 0), ByteVector.empty, 0L) :: Nil,
    txOut = TxOut(Satoshi(200000L), ownScript(0)) :: TxOut(Satoshi(100000L), ownScript(1)) :: Nil, lockTime = 0L)

  val header1: BlockHeader = base.mine(Block.RegtestGenesisBlock.header, fundingTx.hash)
  val chain: Blockchain = Blockchain.addHeaders(Blockchain.fromGenesisBlock(regtestHash, Block.RegtestGenesisBlock.header), 1, header1 :: Nil)

  val fast: BroadcastCheck.Timing = BroadcastCheck.Timing(lookups = Seq(50.millis, 200.millis, 400.millis), answer = 800.millis, lastAnswer = 250.millis)
  // A check is not over while a test runs
  val slow: BroadcastCheck.Timing = BroadcastCheck.Timing(lookups = Seq(1.minute), answer = 1.minute, lastAnswer = 1.minute)

  LNParams.connectionProvider = new ClearnetConnectionProvider
  LNParams.logBag = new SQLiteLog(null) { override def put(tag: String, content: String): Unit = () }

  def eventually(what: String)(condition: => Boolean): Unit = {
    val deadline = System.currentTimeMillis + 20000L
    while (!condition) if (System.currentTimeMillis < deadline) Thread sleep 20L else throw new AssertionError(s"This has not happened: $what")
  }

  // An app from its start to its end, what it has stored can be given to a next one
  class App(network: TestElectrumNetwork, servers: Seq[TestElectrumNetwork#Server], stored: PersistentData, timing: BroadcastCheck.Timing) {
    val system: ActorSystem = ActorSystem("sent-tx-test")
    val received = new LinkedBlockingQueue[TransactionReceived]
    val notSeen = new LinkedBlockingQueue[TransactionNotSeen]
    val ready = new LinkedBlockingQueue[WalletReady]
    val saved = new AtomicReference[ByteVector]

    object SavedWallets extends WalletDb {
      def remove(pub: Crypto.PublicKey): Unit = ()
      def addChainWallet(info: CompleteChainWalletInfo, data: ByteVector, pub: Crypto.PublicKey): Unit = ()
      def persist(data: PersistentData, lastBalance: Satoshi, pub: Crypto.PublicKey): Unit = saved.set(persistentDataCodec.encode(data).require.toByteVector)
      def updateLabel(label: String, pub: Crypto.PublicKey): Unit = ()
      def listWallets: Iterable[CompleteChainWalletInfo] = Nil
    }

    system.eventStream.subscribe(system.actorOf(Props(new Actor {
      def receive: Receive = { case event: TransactionReceived => received put event case event: TransactionNotSeen => notSeen put event case event: WalletReady => ready put event }
    })), classOf[ElectrumWallet.WalletEvent])

    ElectrumClientPool.loadFromChainHash = _ => servers.map(_.address).toSet
    val pool: ActorRef = system.actorOf(Props(new ElectrumClientPool(new AtomicLong(0L), new AtomicReference(0L -> 0L), regtestHash)(system.dispatcher)))
    val noChainSync: ActorRef = system.actorOf(Props(new Actor { def receive: Receive = { case _ => () } }))

    val walletRef: ActorRef = system.actorOf(Props(new ElectrumWallet(pool, noChainSync, base.params.copy(walletDb = SavedWallets), ewt) { override def checkTiming: BroadcastCheck.Timing = timing }))
    val info: CompleteChainWalletInfo = CompleteChainWalletInfo(SigningWallet(EclairWallet.BIP84, isRemovable = false), ByteVector.empty, Satoshi(0L), label = "test", isCoinControlOn = false)
    val wallet: ElectrumEclairWallet = ElectrumEclairWallet(walletRef, ewt, info)
    walletRef ! persistentDataCodec.encode(stored).require.toByteVector

    // This is what chain sync does each time there is a new master server
    pool ! AddStatusListener(system.actorOf(Props(new Actor { def receive: Receive = { case _: ElectrumReady => walletRef ! chain } })))
    pool ! InitConnect

    def data: ElectrumData = await(wallet.getData).data
    def sent: List[(Transaction, Int)] = data.sentTxs.map(sentTx => sentTx.tx -> sentTx.status)
    def connections: Connections = await((pool ? GetConnections(None))(Timeout(5.seconds)).mapTo[Connections])
    def serverOf(connection: ElectrumClientPool.Connection): TestElectrumNetwork#Server = servers.find(_.address == connection.server).get
    def master: TestElectrumNetwork#Server = serverOf(connections.master.get)
    def makeTx(amount: Long): Try[Transaction] = Try(await(wallet.makeTx(recipient, Satoshi(amount), Map.empty, normalRate)).tx)

    def send(amount: Long): Transaction = {
      val tx = makeTx(amount).get
      assertEquals(BroadcastResult.Sent, await(wallet broadcastDetailed tx))
      tx
    }

    def awaitStatus(tx: Transaction, status: Int): Unit = eventually(s"status is $status")(sent contains Tuple2(tx, status))
    // Its coins are spent for a wallet, and its change is a usual coin
    def awaitSettled(tx: Transaction): Unit = eventually("tx is seen and listed")(sent.contains(tx -> SentTx.SEEN) && data.waitingTxs.isEmpty)

    def close(): Unit = {
      system.shutdown()
      system.awaitTermination(10.seconds)
    }
  }

  def withNetwork(operators: String*)(test: (TestElectrumNetwork, Vector[TestElectrumNetwork#Server]) => Unit): Unit = {
    val network = new TestElectrumNetwork(header1, tipHeight = 1, mined = Map(fundingTx -> 1))
    try test(network, operators.map(network.addServer).toVector) finally network.close()
  }

  def withApp[T](network: TestElectrumNetwork, servers: Seq[TestElectrumNetwork#Server], stored: PersistentData = base.params.emptyPersistentData, timing: BroadcastCheck.Timing = fast)(test: App => T): T = {
    val savedServers = ElectrumClientPool.loadFromChainHash
    val app = new App(network, servers, stored, timing)

    try {
      eventually("wallet has its coins")(app.data != null && app.data.transactions.contains(fundingTx.txid) && app.data.proofs.contains(fundingTx.txid))
      eventually("servers are connected")(app.connections.all.size == math.min(servers.size, 3))
      test(app)
    } finally {
      ElectrumClientPool.loadFromChainHash = savedServers
      app.close()
    }
  }

  // Runs an app and gives what it has stored
  def storedAfter(network: TestElectrumNetwork, servers: Seq[TestElectrumNetwork#Server], timing: BroadcastCheck.Timing = fast)(test: App => Unit): PersistentData =
    persistentDataCodec.decode(withApp(network, servers, timing = timing) { app => test(app); app }.saved.get.toBitVector).require.value

  def change(tx: Transaction): Satoshi = tx.txOut.filter(_.publicKeyScript != recipient).map(_.amount).sum
  def spent(tx: Transaction): Set[OutPoint] = tx.txIn.map(_.outPoint).toSet

  @Test
  def paymentIsSeenByAnotherServer: Unit = withNetwork("a", "b", "c") { (network, servers) =>
    withApp(network, servers) { app =>
      assertEquals(Satoshi(300000L), app.data.balance)
      val tx = app.send(50000L)
      app.awaitSettled(tx)

      // One server has got it and others were only asked for it
      assertEquals(Vector(tx), servers.flatMap(_.broadcasted))
      assertEquals(Satoshi(200000L) + change(tx), app.data.balance)
      assertEquals(Satoshi(0L), app.data.waitingChange)
      assertTrue(app.notSeen.isEmpty)

      // Its change can be spent now. A tx which a network has is not sent again
      assertTrue(app.makeTx(200000L + change(tx).toLong - 5000L).isSuccess)
      assertEquals(BroadcastResult.Sent, await(app.wallet broadcastDetailed tx))
      assertEquals(1, servers.flatMap(_.broadcasted).size)
    }
  }

  // Its coins are reserved before anyone gets it, and are not lost for a user who looks at a balance
  @Test
  def balanceWhilePaymentIsChecked: Unit = withNetwork("a", "b", "c") { (network, servers) =>
    withApp(network, servers, timing = slow) { app =>
      val tx = app.send(50000L)
      assertEquals(List(tx -> SentTx.CHECKING), app.sent)
      assertEquals(Satoshi(200000L), app.data.balance)
      assertEquals(change(tx), app.data.waitingChange)

      val ready = app.data.lastReadyMessage.get
      val info = app.info.copy(lastBalance = ready.balance, waitingChange = ready.waitingChange, sentTxs = ready.sentTxs)
      assertEquals(Satoshi(200000L) + change(tx), info.balanceWithChange)
      // Reserved coins are not a choice of a user, so these do not get to a list of excluded ones
      assertEquals(Nil, ready.excludedOutPoints)
      assertTrue(ready.unExcludedUtxos.forall(utxo => !spent(tx).contains(utxo.item.outPoint)))
    }
  }

  @Test
  def withheldPaymentGoesThroughAnotherServer: Unit = withNetwork("a", "b", "c") { (network, servers) =>
    withApp(network, servers) { app =>
      val thief = app.master
      thief.behaviour = Withholds
      val tx = app.send(50000L)
      app.awaitSettled(tx)

      assertEquals(Vector(tx), network.mempool)
      assertEquals(Vector(tx, tx), servers.flatMap(_.broadcasted))
      assertTrue(app.notSeen.isEmpty)
      // It is not a master anymore, and it is still connected
      assertNotEquals(thief, app.master)
      assertTrue(app.connections.others.map(app.serverOf) contains thief)
    }
  }

  @Test
  def otherCoinsAreUsedWhilePaymentIsNotSeen: Unit = withNetwork("a", "b", "c") { (network, servers) =>
    withApp(network, servers) { app =>
      servers.foreach(_.behaviour = Discards)
      val tx = app.send(50000L)
      app.awaitStatus(tx, SentTx.NOT_SEEN)
      eventually("a user is told")(app.notSeen.size == 1)
      assertEquals(tx, app.notSeen.peek.tx)
      // It is in a list although no server lists it, and it is not taken as a failed one
      assertTrue(app.received.asScala.exists(event => event.tx == tx && event.sent == Satoshi(100000L) && event.received == change(tx)))
      assertFalse(await(app.wallet doubleSpent tx).isDoubleSpent)

      assertEquals(Satoshi(200000L), app.data.balance)
      assertEquals(change(tx), app.data.waitingChange)

      // The same amount would take a smaller coin if it was not reserved
      servers.foreach(_.behaviour = Honest)
      val tx1 = app.send(50000L)
      assertTrue(spent(tx).intersect(spent(tx1)).isEmpty)
      assertFalse(tx1.txIn.exists(_.outPoint.txid == tx.txid))
      // Change goes to another address
      assertTrue(tx.txOut.map(_.publicKeyScript).toSet.intersect(tx1.txOut.map(_.publicKeyScript).toSet) == Set(recipient))
      app.awaitStatus(tx1, SentTx.SEEN)

      // There is enough money for this, but not enough of coins which can be spent
      eventually("change of a second payment is there")(app.data.balance == change(tx1))
      assertTrue(app.makeTx(change(tx1).toLong + 10000L).isFailure)
      app.awaitStatus(tx, SentTx.NOT_SEEN)
      assertEquals(Vector(tx1), network.mempool)
    }
  }

  @Test
  def notSeenPaymentIsSentAgain: Unit = withNetwork("a", "b", "c") { (network, servers) =>
    withApp(network, servers) { app =>
      servers.foreach(_.behaviour = Discards)
      val tx = app.send(50000L)
      app.awaitStatus(tx, SentTx.NOT_SEEN)

      // A user asks for it, an answer does not wait for a check
      servers.foreach(_.behaviour = Honest)
      assertEquals(BroadcastResult.Sent, await(app.wallet broadcastDetailed tx))
      app.awaitSettled(tx)
      assertEquals(Vector(tx), network.mempool)
      assertEquals(1, app.notSeen.size)
    }
  }

  @Test
  def notSeenPaymentIsSentAgainAfterRestart: Unit = for (timing <- Seq(fast, slow)) withNetwork("a", "b", "c") { (network, servers) =>
    // An app is closed after a check is over, and in the middle of it
    var tx: Transaction = null
    servers.foreach(_.behaviour = Discards)
    val stored = storedAfter(network, servers, timing) { app =>
      tx = app.send(50000L)
      app.awaitStatus(tx, if (timing == fast) SentTx.NOT_SEEN else SentTx.CHECKING)
    }

    assertEquals(List(tx), stored.sentTxs.map(_.tx))
    assertTrue(stored.sentTxs.head.sentTo.nonEmpty)
    val broadcastedBefore = servers.flatMap(_.broadcasted).size

    servers.foreach(_.behaviour = Honest)
    withApp(network, servers, stored) { app =>
      app.awaitSettled(tx)
      assertEquals(Vector(tx), network.mempool)
      assertTrue(servers.flatMap(_.broadcasted).size > broadcastedBefore)
      // It is told only once, right after a user sends it
      assertTrue(app.notSeen.isEmpty)
    }
  }

  // Somebody else has relayed it in the meantime
  @Test
  def paymentWhichIsSeenLaterIsNotSentAgain: Unit = withNetwork("a", "b", "c", "d", "e") { (network, servers) =>
    var tx: Transaction = null
    servers.foreach(_.behaviour = Discards)
    val stored = storedAfter(network, servers) { app =>
      tx = app.send(50000L)
      app.awaitStatus(tx, SentTx.NOT_SEEN)
    }

    network.relay(tx)
    val broadcastedBefore = servers.flatMap(_.broadcasted).size
    withApp(network, servers, stored)(_ awaitSettled tx)
    assertEquals(broadcastedBefore, servers.flatMap(_.broadcasted).size)
  }

  @Test
  def rejectedPaymentIsNotKept: Unit = withNetwork("a", "b", "c") { (network, servers) =>
    withApp(network, servers) { app =>
      servers.foreach(_.behaviour = Rejects("the transaction was rejected by network rules.\n\nmin relay fee not met, 100 < 141"))
      val result = await(app.wallet broadcastDetailed app.makeTx(50000L).get)
      assertEquals(Some(141L), result.asInstanceOf[BroadcastResult.ExplicitRejected].requiredTotalFeeSat)
      assertEquals(1, servers.flatMap(_.broadcasted).size)

      assertEquals(Nil, app.sent)
      assertEquals(Satoshi(300000L), app.data.balance)
      assertEquals(Nil, persistentDataCodec.decode(app.saved.get.toBitVector).require.value.sentTxs)
      assertTrue(app.received.asScala.forall(_.tx == fundingTx))
      assertTrue(app.notSeen.isEmpty)
    }
  }

  // A server was silent for so long that a user was told that a payment is sent, and then it says that it does not take it
  @Test
  def paymentWhichIsRejectedTooLateIsNotKept: Unit = withNetwork("a", "b", "c") { (network, servers) =>
    withApp(network, servers, timing = BroadcastCheck.Timing(lookups = Seq(50.millis, 5.seconds), answer = 200.millis, lastAnswer = 250.millis)) { app =>
      val rejected = new LinkedBlockingQueue[TransactionRejected]
      app.system.eventStream.subscribe(app.system.actorOf(Props(new Actor { def receive: Receive = { case event: TransactionRejected => rejected put event } })), classOf[TransactionRejected])

      app.master.behaviour = RejectsLate("min relay fee not met, 100 < 141", delay = 1000L)
      val tx = app.send(50000L)
      assertEquals(List(tx -> SentTx.CHECKING), app.sent)

      val event = rejected.poll(20, TimeUnit.SECONDS)
      assertEquals(tx, event.tx)
      assertEquals("min relay fee not met, 100 < 141", event.reason)
      assertEquals(Vector(tx), servers.flatMap(_.broadcasted))

      // Its coins can be spent again, and it is not shown as a tx which is on its way
      assertEquals(Nil, app.sent)
      assertEquals(Satoshi(300000L), app.data.balance)
      assertEquals(Nil, persistentDataCodec.decode(app.saved.get.toBitVector).require.value.sentTxs)
      assertTrue(await(app.wallet doubleSpent tx).isDoubleSpent)
      assertTrue(app.notSeen.isEmpty)
    }
  }

  // Such a reason comes from a second server, a first one has taken a tx
  @Test
  def reasonIsShownIfPaymentIsNotSeen: Unit = withNetwork("a", "b", "c") { (network, servers) =>
    withApp(network, servers) { app =>
      servers.foreach(_.behaviour = Rejects("min relay fee not met, 100 < 141"))
      app.master.behaviour = Discards
      val tx = app.send(50000L)
      app.awaitStatus(tx, SentTx.NOT_SEEN)
      eventually("a user is told")(app.notSeen.size == 1)
      assertEquals(Some("min relay fee not met, 100 < 141"), app.notSeen.peek.reason)
      assertEquals(Satoshi(200000L), app.data.balance)
    }
  }

  @Test
  def ownServerIsTheOnlyOneWhichIsUsed: Unit = for (behaviour <- Seq(Honest, Denies, Discards)) withNetwork("a", "b", "c") { (network, servers) =>
    withApp(network, servers.take(1)) { app =>
      servers.head.behaviour = behaviour
      val tx = app.send(50000L)
      if (behaviour == Honest) app.awaitSettled(tx) else app.awaitStatus(tx, SentTx.NOT_SEEN)
      assertEquals(Vector(tx), servers.head.broadcasted)
    }

    assertTrue(servers.tail.forall(_.connections.isEmpty))
  }

  // It is not known if a tx is sent then: a wallet used to be blocked by this
  @Test
  def serverWhichDoesNotAnswerBlocksNothing: Unit = withNetwork("a", "b", "c") { (network, servers) =>
    withApp(network, servers) { app =>
      app.master.behaviour = Silent(isRelayed = false)
      val tx = app.send(50000L)
      app.awaitSettled(tx)
      val tx1 = app.send(50000L)
      app.awaitSettled(tx1)
      assertEquals(Set(tx, tx1), network.mempool.toSet)
    }
  }

  @Test
  def nothingIsKeptWithoutConnection: Unit = withNetwork("a") { (network, servers) =>
    withApp(network, servers) { app =>
      val tx = app.makeTx(50000L).get
      servers.head.close()
      eventually("a connection is lost")(app.connections.master.isEmpty)
      assertEquals(BroadcastResult.NotSent, await(app.wallet broadcastDetailed tx))
      assertEquals(Nil, app.sent)
      assertEquals(Satoshi(300000L), app.data.balance)
    }
  }

  @Test
  def boostReplacesPaymentWhichIsNotSeen: Unit = withNetwork("a", "b", "c") { (network, servers) =>
    withApp(network, servers) { app =>
      servers.foreach(_.behaviour = Discards)
      val tx = app.send(50000L)
      app.awaitStatus(tx, SentTx.NOT_SEEN)

      // A replacement is rejected, so a first tx is still kept
      servers.foreach(_.behaviour = Rejects("insufficient fee, rejecting replacement"))
      val bumped = await(app.wallet.makeRBFBump(tx, bumpedRate)).result.right.get.tx
      assertEquals(Satoshi(50000L), bumped.txOut.filter(_.publicKeyScript == recipient).map(_.amount).sum)
      assertTrue(spent(tx).intersect(spent(bumped)).nonEmpty)
      assertFalse(await(app.wallet broadcast bumped))
      assertEquals(List(tx), app.sent.map(_._1))
      assertEquals(Satoshi(200000L), app.data.balance)

      // This one is not seen too, so any of them may get to a block: money is counted once
      servers.foreach(_.behaviour = Discards)
      assertTrue(await(app.wallet broadcast bumped))
      app.awaitStatus(bumped, SentTx.NOT_SEEN)
      assertEquals(List(tx, bumped), app.sent.map(_._1))
      assertEquals(change(bumped), app.data.waitingChange)
      assertEquals(Satoshi(200000L), app.data.balance)

      servers.foreach(_.behaviour = Honest)
      assertTrue(await(app.wallet broadcast bumped))
      app.awaitSettled(bumped)
      assertEquals(List(bumped), app.sent.map(_._1))
      assertEquals(Vector(bumped), network.mempool)
      assertEquals(Satoshi(200000L) + change(bumped), app.data.balance)
    }
  }

  // All money is sent to one recipient, and a part of it can not be spent now: a higher fee must not be taken from what this recipient gets
  @Test
  def boostDoesNotTakeFeeFromRecipientWhileCoinsAreReserved: Unit = withNetwork("a", "b", "c") { (network, servers) =>
    withApp(network, servers) { app =>
      servers.foreach(_.behaviour = Discards)
      val tx = app.send(50000L)
      app.awaitStatus(tx, SentTx.NOT_SEEN)
      val all = app.send(200000L)
      assertEquals(1, all.txOut.size)

      app.awaitStatus(all, SentTx.NOT_SEEN)
      assertEquals(Satoshi(0L), app.data.balance)
      assertEquals(Left(ElectrumWallet.GENERATION_FAIL), await(app.wallet.makeRBFBump(all, bumpedRate)).result)
    }
  }

  // Its coins would be reserved forever otherwise: such a tx has a final sequence, and a server may never take it
  @Test
  def fundingTxWhichIsNotSeenCanBeCancelled: Unit = withNetwork("a", "b", "c") { (network, servers) =>
    withApp(network, servers) { app =>
      val fundingScript = Script.write(Script.pay2wsh(Script.pay2wpkh(Crypto.PrivateKey(ByteVector32.One).publicKey)))
      val tx = await(app.wallet.makeFundingTx(fundingScript, Satoshi(150000L), normalRate)).tx
      assertEquals(Left(ElectrumWallet.RBF_DISABLED), await(app.wallet.makeRBFReroute(tx, bumpedRate, ownScript(2))).result)

      servers.foreach(_.behaviour = Discards)
      assertTrue(await(app.wallet broadcast tx))
      app.awaitStatus(tx, SentTx.NOT_SEEN)
      // A channel depends on its txid, so it can not be boosted
      assertEquals(Left(ElectrumWallet.RBF_DISABLED), await(app.wallet.makeRBFBump(tx, bumpedRate)).result)

      servers.foreach(_.behaviour = Honest)
      val cancel = await(app.wallet.makeRBFReroute(tx, bumpedRate, ownScript(2))).result.right.get.tx
      assertEquals(spent(tx), spent(cancel))
      assertTrue(await(app.wallet broadcast cancel))
      app.awaitSettled(cancel)
      assertEquals(List(cancel), app.sent.map(_._1))
      assertEquals(Satoshi(300000L) - (cancel.txIn.map(txIn => fundingTx.txOut(txIn.outPoint.index.toInt).amount).sum - cancel.txOut.map(_.amount).sum), app.data.balance)
    }
  }

  // Servers have dropped a tx from their mempools: a wallet sends it again, and its coins are not used for anything else
  @Test
  def droppedPaymentIsSentAgain: Unit = withNetwork("a", "b", "c") { (network, servers) =>
    withApp(network, servers) { app =>
      val tx = app.send(50000L)
      app.awaitSettled(tx)
      val broadcastedBefore = servers.flatMap(_.broadcasted).size

      network.update { network.mempool = Vector.empty }
      eventually("tx is sent again")(servers.flatMap(_.broadcasted).size > broadcastedBefore)
      app.awaitSettled(tx)
      assertEquals(Vector(tx), network.mempool)
      assertFalse(await(app.wallet doubleSpent tx).isDoubleSpent)
    }
  }

  // A network drops a second payment too once a first one is boosted, so it can never be confirmed
  @Test
  def paymentWhichDependsOnReplacedOneIsForgotten: Unit = withNetwork("a", "b", "c") { (network, servers) =>
    withApp(network, servers) { app =>
      val tx = app.send(50000L)
      app.awaitSettled(tx)
      val child = app.send(210000L)
      app.awaitSettled(child)
      assertTrue(child.txIn.exists(_.outPoint.txid == tx.txid))

      val bumped = await(app.wallet.makeRBFBump(tx, bumpedRate)).result.right.get.tx
      assertTrue(await(app.wallet broadcast bumped))
      eventually("a boosted payment is seen and listed")(app.sent.contains(bumped -> SentTx.SEEN) && app.data.isListed(bumped.txid))
      eventually("nothing else is left")(app.sent.size == 1 && app.data.waitingTxs.isEmpty)
      assertEquals(Satoshi(200000L) + change(bumped), app.data.balance)
      assertEquals(Satoshi(0L), app.data.waitingChange)
      assertEquals(Vector(bumped), network.mempool)
    }
  }

  // Histories of scripts come one by one: a first of them which has a tx does not tell that coins of others are spent
  @Test
  def coinsAreReservedUntilTheirHistoriesHaveTx: Unit = withNetwork("a", "b", "c") { (network, servers) =>
    withApp(network, servers) { app =>
      val tx = app.send(250000L)
      app.awaitSettled(tx)
      assertEquals(2, tx.txIn.size)

      val coins = Set(0L, 1L).map(id => computeScriptHash(ownScript(id)))
      eventually("each history has a tx")(coins.forall(scriptHash => app.data.history(scriptHash).exists(_.txHash == tx.txid)))
      val data = app.data
      assertEquals(change(tx), data.balance)

      // This is what a wallet has once a server has only told about change
      val early = data.copy(history = data.history.map { case (scriptHash, items) => scriptHash -> (if (coins contains scriptHash) items.filterNot(_.txHash == tx.txid) else items) })
      assertTrue(early.isListed(tx.txid))
      assertEquals(Satoshi(0L), early.balance)
      assertEquals(change(tx), early.waitingChange)
      assertEquals(List(tx), early.waitingTxs.map(_.tx))

      // A proof ends a wait for a tx, its coins are spent all the same
      val proven = early.copy(proofs = early.proofs.updated(tx.txid, GetMerkleResponse(tx.txid, Nil, 1, 0, None))).withoutSettledTxs
      assertEquals(Nil, proven.sentTxs)
      assertEquals(change(tx), proven.balance)
    }
  }

  // Both payments are on their way, a second one takes change of a first one
  @Test
  def changeWhichIsSpentIsNotCounted: Unit = withNetwork("a", "b", "c") { (network, servers) =>
    withApp(network, servers) { app =>
      val tx = app.send(50000L)
      app.awaitSettled(tx)
      val child = app.send(210000L)
      app.awaitSettled(child)
      val data = app.data

      // A server does not list them anymore
      val unlisted = data.copy(history = data.history.map { case (scriptHash, items) => scriptHash -> items.filterNot(item => item.txHash == tx.txid || item.txHash == child.txid) })
      assertEquals(List(tx, child), unlisted.waitingTxs.map(_.tx))
      assertEquals(Satoshi(0L), unlisted.balance)
      assertEquals(change(child), unlisted.waitingChange)
    }
  }

  // There may be no connection for a long time after an app is started
  @Test
  def paymentIsKnownBeforeConnection: Unit = withNetwork("a") { (network, servers) =>
    var tx: Transaction = null
    val stored = storedAfter(network, servers, slow) { app => tx = app.send(50000L) }
    val savedServers = ElectrumClientPool.loadFromChainHash
    servers.head.close()

    val app = new App(network, servers, stored, slow)
    try {
      val event = app.ready.poll(5, TimeUnit.SECONDS)
      assertNotNull("a wallet tells what it has", event)
      assertEquals(List(tx), event.sentTxs.map(_.tx))
      assertEquals(Satoshi(200000L), event.balance)
      assertEquals(change(tx), event.waitingChange)
      assertTrue(app.connections.master.isEmpty)
    } finally {
      ElectrumClientPool.loadFromChainHash = savedServers
      app.close()
    }
  }

  private val spend = base.spend(EclairWallet.BIP84, Satoshi(150000L))

  @Test
  def paymentsWhichDependOnLostOneAreDropped: Unit = {
    val (data, tx) = spend
    def spendTo(parent: Transaction, index: Int): Transaction = Transaction(version = 2, txIn = TxIn(OutPoint(parent, index), ByteVector.empty, 0L) :: Nil, txOut = TxOut(Satoshi(10000L), ownScript(0)) :: Nil, lockTime = 0L)
    val child = spendTo(tx, tx.txOut.indexWhere(_.publicKeyScript != recipient))
    val grandchild = spendTo(child, index = 0)
    val rival = tx.copy(lockTime = 1L)

    def withRival(status: Int): ElectrumData = data.copy(sentTxs = SentTx(tx, SentTx.SEEN) :: SentTx(child, SentTx.SEEN) :: SentTx(grandchild, SentTx.NOT_SEEN) :: SentTx(rival, status) :: Nil)

    // It is not known yet which one gets to a block: all are kept, but only the last one is counted
    for (status <- Seq(SentTx.CHECKING, SentTx.NOT_SEEN)) {
      val pending = withRival(status)
      assertEquals(pending, pending.withoutSettledTxs)
      assertEquals(List(rival), pending.currentSentTxs.map(_.tx))
      assertEquals(change(rival), pending.waitingChange)
    }

    assertEquals(List(rival), withRival(SentTx.SEEN).withoutSettledTxs.sentTxs.map(_.tx))

    // A parent is not sent by this app, and another tx which spends its coins is in a block
    val transactions = data.transactions.updated(tx.txid, tx).updated(rival.txid, rival)
    val children = data.copy(transactions = transactions, sentTxs = SentTx(child, SentTx.SEEN) :: SentTx(grandchild, SentTx.NOT_SEEN) :: Nil)
    assertEquals(children, children.withoutSettledTxs)
    assertEquals(Nil, children.copy(proofs = Map(rival.txid -> GetMerkleResponse(rival.txid, Nil, 1, 0, None))).withoutSettledTxs.sentTxs)
    // It is fine if it is a parent which is there
    assertEquals(children.sentTxs, children.copy(proofs = Map(tx.txid -> GetMerkleResponse(tx.txid, Nil, 1, 0, None))).withoutSettledTxs.sentTxs)
  }

  @Test
  def sentTxIsDoneWithOnceBlockHasItOrItsCoins: Unit = {
    val (data, tx) = spend
    val sent = data.copy(sentTxs = SentTx(tx, SentTx.NOT_SEEN) :: Nil)
    assertEquals(sent, sent.withoutSettledTxs)
    assertEquals(Satoshi(0L), sent.balance)

    val proof = GetMerkleResponse(tx.txid, Nil, 1, 0, None)
    assertEquals(Nil, sent.copy(transactions = sent.transactions.updated(tx.txid, tx), proofs = Map(tx.txid -> proof)).withoutSettledTxs.sentTxs)

    // Another wallet with the same seed has spent these coins, a tx in mempool is not enough
    val other = base.spend(EclairWallet.BIP84, Satoshi(120000L))._2
    val listed = sent.copy(transactions = sent.transactions.updated(other.txid, other))
    assertEquals(sent.sentTxs, listed.withoutSettledTxs.sentTxs)
    assertEquals(Nil, listed.copy(proofs = Map(other.txid -> proof.copy(txid = other.txid))).withoutSettledTxs.sentTxs)
  }

  @Test
  def sentTxsAreStoredAndOldDataIsRead: Unit = {
    val (data, tx) = spend
    val sentTxs = SentTx(tx, SentTx.NOT_SEEN, Set("a", "b")) :: SentTx(tx.copy(lockTime = 1L), SentTx.SEEN) :: Nil
    val stored = data.copy(sentTxs = sentTxs, excludedOutPoints = tx.txIn.map(_.outPoint).toList).toPersistent
    assertEquals(stored, persistentDataCodec.decode(persistentDataCodec.encode(stored).require).require.value)

    // An older version has stored the same fields without these txs
    val withoutSentTxs = stored.copy(sentTxs = Nil)
    val old = persistentDataCodec.encode(withoutSentTxs).require.dropRight(sentTxsCodec.encode(Nil).require.size)
    assertEquals(withoutSentTxs, persistentDataCodec.decode(old).require.value)
  }
}
