package fr.acinq.eclair

import akka.actor.{Actor, ActorRef, ActorSystem, Props}
import akka.pattern.ask
import akka.util.Timeout
import fr.acinq.bitcoin._
import fr.acinq.eclair.TestElectrumNetwork._
import fr.acinq.eclair.blockchain.electrum.ElectrumClientPool._
import fr.acinq.eclair.blockchain.electrum.ElectrumWatcher.ChannelTxsNotSeen
import fr.acinq.eclair.blockchain.electrum._
import fr.acinq.eclair.blockchain.{PublishAsap, WatchConfirmed, WatchSpent}
import fr.acinq.eclair.channel.{BITCOIN_OUTPUT_SPENT, BITCOIN_TX_CONFIRMED}
import immortan.{ClearnetConnectionProvider, LNParams}
import org.junit.Assert._
import org.junit.Test
import scodec.bits.ByteVector

import java.util.concurrent.atomic.{AtomicLong, AtomicReference}
import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}
import scala.concurrent.Await
import scala.concurrent.duration._

// A real watcher, a real pool of clients and servers which it is connected to over TCP
class ChannelTxSpec {
  val base = new ForgedTxSpec
  import base.regtestHash

  def script(id: Int): ByteVector = Script.write(Script.pay2wpkh(Crypto.PrivateKey(ByteVector32(ByteVector.fill(32)(id))).publicKey))
  def spend(parent: Transaction, index: Int, toScript: Int, amount: Long = 9000L): Transaction =
    Transaction(version = 2, txIn = TxIn(OutPoint(parent, index), ByteVector.empty, TxIn.SEQUENCE_FINAL) :: Nil, txOut = TxOut(Satoshi(amount), script(toScript)) :: Nil, lockTime = 0L)

  // A commit tx of a peer which is in a block, and our claims of its outputs
  val commitTx: Transaction = Transaction(version = 2, txIn = TxIn(OutPoint(ByteVector32.One, 0), ByteVector.empty, 0L) :: Nil, txOut = for (id <- (1 to 60).toList) yield TxOut(Satoshi(10000L), script(id)), lockTime = 0L)
  val claims: Vector[Transaction] = for (index <- (0 until 60).toVector) yield spend(commitTx, index, toScript = 100)
  val claim: Transaction = claims.head
  // A peer takes the same output, and is the only one whose tx gets to a block
  val rival: Transaction = spend(commitTx, index = 0, toScript = 101)

  val genesis: BlockHeader = Block.RegtestGenesisBlock.header
  val headers: Vector[BlockHeader] = Vector(commitTx.hash, ByteVector32.Zeroes, rival.hash, ByteVector32.Zeroes, ByteVector32.Zeroes).scanLeft(genesis)(base.mine).tail

  // Other blocks come after height 2, so a block which has a tx of a peer is not in a chain anymore
  val fork: Vector[BlockHeader] = Vector.fill(4)(ByteVector32.One).scanLeft(headers(1))(base.mine).tail

  val fast: BroadcastCheck.Timing = BroadcastCheck.Timing(lookups = Seq(50.millis, 200.millis, 400.millis), answer = 800.millis, lastAnswer = 250.millis)

  LNParams.connectionProvider = new ClearnetConnectionProvider

  def eventually(what: String)(condition: => Boolean): Unit = {
    val deadline = System.currentTimeMillis + 20000L
    while (!condition) if (System.currentTimeMillis < deadline) Thread sleep 20L else throw new AssertionError(s"This has not happened: $what")
  }

  class App(val servers: Vector[TestElectrumNetwork#Server], known: Vector[TestElectrumNetwork#Server]) {
    val system: ActorSystem = ActorSystem("channel-tx-test")
    val warnings = new LinkedBlockingQueue[ChannelTxsNotSeen]
    system.eventStream.subscribe(system.actorOf(Props(new Actor { def receive: Receive = { case event: ChannelTxsNotSeen => warnings put event } })), classOf[ChannelTxsNotSeen])

    ElectrumClientPool.loadFromChainHash = _ => known.map(_.address).toSet
    val pool: ActorRef = system.actorOf(Props(new ElectrumClientPool(new AtomicLong(0L), new AtomicReference(0L -> 0L), regtestHash)(system.dispatcher)))
    val channel: ActorRef = system.actorOf(Props(new Actor { def receive: Receive = { case _ => () } }))
    val watcher: ActorRef = system.actorOf(Props(new ElectrumWatcher(pool, channel, base.NoHeaders) { override def checkTiming: BroadcastCheck.Timing = fast }))

    def connections: Connections = Await.result((pool ? GetConnections(None))(Timeout(5.seconds)).mapTo[Connections], 5.seconds)
    def connected: Vector[TestElectrumNetwork#Server] = { val addresses = connections.all.map(_.server); servers.filter(server => addresses contains server.address) }
    // A chain of validated headers has come from chain sync
    def blocks(height: Int): Unit = system.eventStream.publish(Blockchain.addHeaders(Blockchain.fromGenesisBlock(regtestHash, genesis), 1, headers take height))
    def chain(chainHeaders: Vector[BlockHeader]): Unit = system.eventStream.publish(Blockchain.addHeaders(Blockchain.fromGenesisBlock(regtestHash, genesis), 1, chainHeaders))
    def publish(txs: Transaction*): Unit = txs.map(PublishAsap).foreach(watcher ! _)

    // An output which our tx takes is watched, and so is a confirmation of a tx of a peer which takes it
    // A watcher tells that a tx is confirmed in the same step in which it checks a proof of that tx, so a proof is known to it once this is over
    class Proof(seen: LinkedBlockingQueue[Any]) { def await: Unit = assertNotNull("a proof of a tx is checked", seen.poll(20L, TimeUnit.SECONDS)) }
    def proofOf(tx: Transaction): Proof = {
      val seen = new LinkedBlockingQueue[Any]
      val probe = system.actorOf(Props(new Actor { def receive: Receive = { case message => seen put message } }))
      watcher ! WatchSpent(channel, commitTx, 0, BITCOIN_OUTPUT_SPENT)
      watcher ! WatchConfirmed(probe, tx, BITCOIN_TX_CONFIRMED(tx), minDepth = 1L)
      new Proof(seen)
    }
    def nextWarning: Set[ByteVector32] = Option(warnings.poll(20, TimeUnit.SECONDS)).map(_.txids).orNull

    def broadcasted(tx: Transaction): Int = servers.flatMap(_.broadcasted).count(_ == tx)
    // This one is sent after everything which had to be sent before it
    def assertNotSentAgain(tx: Transaction, height: Int): Unit = {
      val (before, marker) = (broadcasted(tx), spend(commitTx, index = 59, toScript = 102, amount = height))
      blocks(height)
      publish(marker)
      eventually("a next tx is sent")(connected.forall(_.broadcasted contains marker))
      assertEquals(before, broadcasted(tx))
    }
  }

  def withApp(operators: String*)(test: (App, TestElectrumNetwork) => Unit): Unit = withKnownServers(operators.size, operators: _*)(test)

  def withKnownServers(count: Int, operators: String*)(test: (App, TestElectrumNetwork) => Unit): Unit = {
    val savedServers = ElectrumClientPool.loadFromChainHash
    val network = new TestElectrumNetwork(headers.head, tipHeight = 1, mined = Map(commitTx -> 1))
    val servers = operators.map(network.addServer).toVector
    val app = new App(servers, servers take count)

    try {
      app.pool ! InitConnect
      eventually("servers are connected")(app.connections.all.size == math.min(count, 3))
      app.blocks(1)
      test(app, network)
    } finally {
      ElectrumClientPool.loadFromChainHash = savedServers
      app.system.shutdown()
      app.system.awaitTermination(10.seconds)
      network.close()
    }
  }

  // Others get nothing but a question, and this goes over a connection which is made for it
  @Test
  def txGoesToAllConnectedServersAtOnce: Unit = withApp("a", "b", "c", "d") { (app, _) =>
    val other = app.servers.diff(app.connected).head
    app.publish(claim)
    eventually("another server is asked")(other.lookedFor.nonEmpty)
    assertEquals(Vector.fill(3)(Vector(claim)), app.connected.map(_.broadcasted))
    assertEquals(Set(claim.txid.toHex), other.lookedFor.toSet)
    assertTrue(other.broadcasted.isEmpty)
    app.assertNotSentAgain(claim, height = 2)
    assertTrue(app.warnings.isEmpty)
  }

  @Test
  def withheldTxGoesThroughAnotherServer: Unit = for (behaviour <- Seq(Withholds, Discards, Rejects("bad-txns-inputs-missingorspent"), Silent(isRelayed = false))) {
    withApp("a", "b", "c", "d", "e") { (app, network) =>
      app.connected.foreach(_.behaviour = behaviour)
      app.publish(claim)
      eventually("a network has a tx")(network.mempool == Vector(claim))
      eventually("one more server is asked")(app.servers.diff(app.connected).forall(_.lookedFor.nonEmpty))
      assertEquals(4, app.broadcasted(claim))
      assertTrue(app.warnings.isEmpty)
    }
  }

  @Test
  def txIsSentOnEachBlockUntilItIsSeen: Unit = withApp("a", "b", "c", "d", "e") { (app, network) =>
    app.servers.foreach(_.behaviour = Discards)
    app.publish(claim)
    eventually("it goes through one more server")(app.broadcasted(claim) == 4)
    assertTrue(app.warnings.isEmpty)

    // A block comes while a first check is still running, a tx is sent again all the same. Servers which have not got it are used first
    app.blocks(2)
    assertEquals(Set(claim.txid), app.nextWarning)
    eventually("each server has got it")(app.servers.forall(_.broadcasted.nonEmpty))

    // By now each server has got it from us, so two of them are asked
    app.servers.foreach(_.behaviour = Honest)
    app.blocks(3)
    assertEquals(Set.empty, app.nextWarning)
    assertEquals(Vector(claim), network.mempool)
    app.assertNotSentAgain(claim, height = 4)
  }

  // There is no need to wait for a block if a server is changed
  @Test
  def txIsSentOnceServerIsChanged: Unit = withApp("a", "b", "c", "d") { (app, network) =>
    app.servers.foreach(_.behaviour = Discards)
    app.publish(claim)
    eventually("a check is over")(app.broadcasted(claim) == 4)
    Thread sleep 1500L
    app.servers.foreach(_.behaviour = Honest)
    app.pool ! ReplaceMaster(app.connections.master.get.client)
    eventually("a network has a tx")(network.mempool == Vector(claim))
  }

  @Test
  def txIsForgottenOnceItsOutputIsTaken: Unit = withApp("a", "b", "c", "d") { (app, network) =>
    app.servers.foreach(_.behaviour = Discards)
    // It takes an output of a claim, so it can not get to a block without it
    val child = spend(claim, index = 0, toScript = 103)
    app.watcher ! WatchSpent(app.channel, commitTx, 0, BITCOIN_OUTPUT_SPENT)
    app.publish(claim, child, claims(1))
    eventually("a first check is over")(app.broadcasted(claims(1)) == 4)
    app.blocks(2)
    assertTrue(Set(claim, child, claims(1)).map(_.txid) subsetOf Iterator.continually(app.nextWarning).take(3).reduce(_ ++ _))

    // It is not enough that a server lists a tx of a peer, there must be a proof for our header
    network.update { network.mempool = Vector(rival) }
    app.blocks(3)
    network.update { network.mempool = Vector.empty; network.mined += rival -> 3 }
    eventually("only one tx is left")(Option(app.nextWarning).contains(Set(claims(1).txid)))
    app.assertNotSentAgain(claim, height = 4)
    app.assertNotSentAgain(child, height = 5)
  }

  // These wait for a block, or for a parent tx to be deep enough, and are not sent to anyone before that
  @Test
  def delayedTxIsForgottenOnceItsOutputIsTaken: Unit = {
    val witness = ScriptWitness(ByteVector.fill(72)(0) :: Crypto.PrivateKey(ByteVector32(ByteVector.fill(32)(1))).publicKey.value :: Nil)
    def delayed(sequence: Long, lockTime: Long): Transaction = claim.copy(txIn = claim.txIn.map(_.copy(sequence = sequence, witness = witness)), lockTime = lockTime)

    for (tx <- Seq(delayed(sequence = 0L, lockTime = 5L), delayed(sequence = 5L, lockTime = 0L))) withApp("a", "b", "c") { (app, network) =>
      val child = spend(tx, index = 0, toScript = 103).copy(lockTime = 5L)
      val childOfDelayed = child.copy(txIn = child.txIn.map(_.copy(sequence = 0L)))
      app.watcher ! WatchSpent(app.channel, commitTx, 0, BITCOIN_OUTPUT_SPENT)
      app.publish(tx, childOfDelayed)
      app.blocks(3)

      network.update { network.mined += rival -> 3 }
      eventually("a proof is asked for")(app.servers.exists(_.proven contains rival.txid.toHex))
      app.assertNotSentAgain(tx, height = 4)
      app.assertNotSentAgain(childOfDelayed, height = 5)
      // A depth of a parent tx is asked for before a tx is sent
      Thread sleep 500L
      assertEquals(0, app.broadcasted(tx))
      assertEquals(0, app.broadcasted(childOfDelayed))
    }
  }

  // The same txs are sent if nobody takes their output
  @Test
  def delayedTxIsSentInTime: Unit = for (lockTime <- Seq(3L, 5L)) withApp("a", "b", "c") { (app, _) =>
    val tx = claim.copy(txIn = claim.txIn.map(_.copy(sequence = 0L)), lockTime = lockTime)
    app.publish(tx)
    app.assertNotSentAgain(tx, height = 2)
    assertEquals(0, app.broadcasted(tx))
    app.blocks(lockTime.toInt)
    eventually("a tx is sent")(app.connected.forall(_.broadcasted contains tx))
  }

  @Test
  def ownServerIsTheOnlyOneWhichIsUsed: Unit = for (behaviour <- Seq(Honest, Discards)) withKnownServers(1, "a", "b", "c") { (app, _) =>
    app.servers.head.behaviour = behaviour
    app.publish(claim)
    eventually("a tx is sent")(app.broadcasted(claim) == 1)

    if (behaviour == Honest) app.assertNotSentAgain(claim, height = 2) else {
      app.blocks(2)
      assertEquals(Set(claim.txid), app.nextWarning)
      eventually("it is sent again")(app.servers.head.broadcasted.size > 1)
    }

    assertTrue(app.servers.tail.forall(_.connections.isEmpty))
  }

  // A channel with many HTLCs gives many txs, there is one more connection for all of them
  @Test
  def manyTxsAreCheckedTogether: Unit = withApp("a", "b", "c", "d", "e", "f") { (app, _) =>
    app.publish(claims: _*)
    def asked = app.servers.diff(app.connected)
    eventually("another server is asked")(asked.flatMap(_.lookedFor).toSet == claims.map(_.txid.toHex).toSet)
    eventually("connected servers have all txs in the same order")(app.connected.forall(_.broadcasted == claims))
    assertTrue(asked.forall(_.broadcasted.isEmpty))
    assertEquals(4, app.servers.map(_.connections.size).sum)
    app.assertNotSentAgain(claim, height = 2)
  }

  // A block which has a tx of a peer may be replaced, and its tx may never get to a block after that
  @Test
  def delayedTxIsSentIfBlockWithRivalIsReplaced: Unit = withApp("a", "b", "c") { (app, network) =>
    val tx = claim.copy(txIn = claim.txIn.map(_.copy(sequence = 0L)), lockTime = 5L)
    val rivalProof = app.proofOf(rival)
    app.publish(tx)
    app.blocks(3)

    network.update { network.mined += rival -> 3 }
    rivalProof.await
    app.assertNotSentAgain(tx, height = 4)
    assertEquals(0, app.broadcasted(tx))

    network.update { network.mined -= rival }
    app.chain(headers.take(2) ++ fork.take(3))
    eventually("a tx is sent")(app.connected.forall(_.broadcasted contains tx))
  }

  @Test
  def delayedTxIsSentIfBlockWithRivalIsReplacedWhileNotConnected: Unit = withApp("a", "b", "c") { (app, network) =>
    val tx = claim.copy(txIn = claim.txIn.map(_.copy(sequence = 0L)), lockTime = 5L)
    val rivalProof = app.proofOf(rival)
    app.publish(tx)
    app.blocks(3)

    network.update { network.mined += rival -> 3 }
    rivalProof.await
    app.assertNotSentAgain(tx, height = 4)

    // A chain changes while a watcher has no connection, and no new block comes after it is connected again
    val chain = headers.take(2) ++ fork.take(3)
    network.update { network.mined -= rival }
    app.watcher ! ElectrumClient.ElectrumDisconnected
    app.chain(chain)
    app.watcher ! ElectrumClient.HeaderSubscriptionResponse(chain.size, chain.last)
    eventually("a tx is sent")(app.connected.forall(_.broadcasted contains tx))
  }

  @Test
  def txIsSentAgainIfBlockWithRivalIsReplaced: Unit = withApp("a", "b", "c", "d") { (app, network) =>
    app.servers.foreach(_.behaviour = Discards)
    val rivalProof = app.proofOf(rival)
    app.publish(claim)
    eventually("a first check is over")(app.broadcasted(claim) == 4)
    app.blocks(3)

    network.update { network.mined += rival -> 3 }
    rivalProof.await

    network.update { network.mined -= rival }
    val before = app.broadcasted(claim)
    app.chain(headers.take(2) ++ fork.take(2))
    app.chain(headers.take(2) ++ fork.take(3))
    eventually("a tx is sent again")(app.broadcasted(claim) > before)
  }
}
