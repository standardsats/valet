package fr.acinq.eclair

import akka.actor.{Actor, ActorRef, ActorSystem, Props, Terminated}
import fr.acinq.bitcoin._
import fr.acinq.eclair.TestElectrumNetwork._
import fr.acinq.eclair.blockchain.bitcoind.rpc.Error
import fr.acinq.eclair.blockchain.electrum.BroadcastCheck.{Answer, Result, SentTo, Timing}
import fr.acinq.eclair.blockchain.electrum.ElectrumClientPool._
import fr.acinq.eclair.blockchain.electrum.{BroadcastCheck, ElectrumClient, ElectrumClientPool, ElectrumWallet}
import immortan.{ClearnetConnectionProvider, LNParams}
import org.junit.Assert._
import org.junit.Test

import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}
import scala.concurrent.duration._

class BroadcastCheckSpec {
  val coins = new ForgedTxSpec
  import coins.{fundingTx, header1, spend}

  val tx: Transaction = spend("BIP84", Satoshi(150000L))._2

  val fast: Timing = Timing(lookups = Seq(50.millis, 150.millis, 300.millis), answer = 700.millis, lastAnswer = 200.millis)

  LNParams.connectionProvider = new ClearnetConnectionProvider

  class Run(connected: Seq[TestElectrumNetwork#Server], others: Seq[TestElectrumNetwork#Server], sentBefore: Set[String], isNew: Boolean, system: ActorSystem, timing: Timing = fast) {
    val reports = new LinkedBlockingQueue[Any]
    val replaced = new LinkedBlockingQueue[ActorRef]

    val clients: Seq[Connection] = connected.map(server => Connection(system.actorOf(Props(new server.Client)), server.address))

    val pool: ActorRef = system.actorOf(Props(new Actor {
      def receive: Receive = {
        case GetConnections(ctx) => sender ! Connections(clients.headOption, clients.drop(1).toList, (connected ++ others).map(_.address).toSet, ctx)
        case ReplaceMaster(client) => replaced put client
      }
    }))

    system.actorOf(Props(new Actor {
      val check: ActorRef = context watch context.actorOf(Props(new BroadcastCheck(tx :: Nil, sentBefore, isNew, toAll = false, pool, timing)(context.dispatcher)))
      def receive: Receive = { case message => reports put message }
    }))

    def next: Any = reports.poll(20, TimeUnit.SECONDS)
    // A check tells who gets a tx before it is sent, and stops once it is over
    def all: List[Any] = Iterator.continually(next).takeWhile(message => message != null && !message.isInstanceOf[Terminated]).toList
  }

  def withNetwork(operators: String*)(test: (Vector[TestElectrumNetwork#Server], ActorSystem, TestElectrumNetwork) => Unit): Unit = {
    val network = new TestElectrumNetwork(header1, tipHeight = 1, mined = Map(fundingTx -> 1))
    val system = ActorSystem("broadcast-check-test")
    try test(operators.map(network.addServer).toVector, system, network) finally {
      system.shutdown()
      network.close()
      system.awaitTermination(10.seconds)
    }
  }

  val ok: Answer = Answer(tx.txid, None)
  val seen: Result = Result(tx.txid, isSeen = true, None)
  def notSeen(error: Option[Error] = None): Result = Result(tx.txid, isSeen = false, error)
  def sentTo(operator: String): SentTo = SentTo(tx.txid, operator)

  @Test
  def honestServerGetsTxOnceAndOthersAreOnlyAskedForIt: Unit = withNetwork("a", "b", "c") { (servers, system, _) =>
    val run = new Run(servers, Nil, Set.empty, isNew = true, system)
    assertEquals(sentTo("a") :: ok :: seen :: Nil, run.all)
    assertEquals(Vector(Vector(tx), Vector.empty, Vector.empty), servers.map(_.broadcasted))
    assertTrue(servers.head.lookedFor.isEmpty)
    // Nothing but a txid is told to others
    assertEquals(Set(tx.txid.toHex), servers.drop(1).flatMap(_.lookedFor).toSet)
    assertTrue(run.replaced.isEmpty)
  }

  @Test
  def withheldTxGoesThroughAnotherServer: Unit = withNetwork("a", "b", "c") { (servers, system, network) =>
    servers.head.behaviour = Withholds
    val run = new Run(servers, Nil, Set.empty, isNew = true, system)
    assertEquals(sentTo("a") :: ok :: sentTo("b") :: seen :: Nil, run.all)
    // It is the very same tx
    assertEquals(Vector(Vector(tx), Vector(tx), Vector.empty), servers.map(_.broadcasted))
    assertEquals(Vector(tx), network.mempool)
    assertEquals(run.clients.head.client, run.replaced.poll(5, TimeUnit.SECONDS))
  }

  // Both servers of an operator say that they have a tx
  @Test
  def serverOfSameOperatorIsNotBelieved: Unit = withNetwork("a", "a", "b", "c") { (servers, system, network) =>
    servers.take(2).foreach(_.behaviour = Withholds)
    val run = new Run(servers.take(3), servers.drop(3), Set.empty, isNew = true, system)
    // Nobody is left among connected servers after it goes through a third one, so one more connection is made
    assertEquals(sentTo("a") :: ok :: sentTo("b") :: seen :: Nil, run.all)
    assertEquals(Vector(Vector(tx), Vector.empty, Vector(tx), Vector.empty), servers.map(_.broadcasted))
    assertEquals(Set(tx.txid.toHex), servers(3).lookedFor.toSet)
    assertEquals(Vector(tx), network.mempool)
  }

  @Test
  def extraConnectionIsClosedOnceCheckIsOver: Unit = withNetwork("a", "a", "a", "b") { (servers, system, _) =>
    val run = new Run(servers.take(3), servers.drop(3), Set.empty, isNew = true, system)
    assertEquals(sentTo("a") :: ok :: seen :: Nil, run.all)
    val socket = servers(3).connections.head.socket
    assertEquals(1, servers(3).connections.size)
    // End of a stream
    assertEquals(-1, { socket.setSoTimeout(5000); socket.getInputStream.read })
  }

  @Test
  def nobodyHasTxWhichAllServersWithhold: Unit = withNetwork("a", "b", "c") { (servers, system, network) =>
    servers.foreach(_.behaviour = Withholds)
    val run = new Run(servers, Nil, Set.empty, isNew = true, system)
    assertEquals(sentTo("a") :: ok :: sentTo("b") :: notSeen() :: Nil, run.all)
    assertTrue(network.mempool.isEmpty)
    // It is not known who is wrong, a fee may be too low
    assertTrue(run.replaced.isEmpty)
  }

  @Test
  def rejectedTxIsNotSentToOthers: Unit = for (message <- Seq("the transaction was rejected by network rules.\n\nmin relay fee not met, 100 < 141", "the transaction was rejected by network rules.\n\nbad-txns-inputs-missingorspent")) {
    withNetwork("a", "b", "c") { (servers, system, _) =>
      servers.head.behaviour = Rejects(message)
      val run = new Run(servers, Nil, Set.empty, isNew = true, system)
      assertEquals(sentTo("a") :: Answer(tx.txid, Some(Error(1, message))) :: Nil, run.all)
      assertEquals(Vector(1, 0, 0), servers.map(_.broadcasted.size))
    }
  }

  // One who sends a tx has been told that it is sent by then, so this must be told too: nobody has this tx
  @Test
  def rejectionWhichComesTooLateIsTold: Unit = withNetwork("a", "b", "c") { (servers, system, _) =>
    servers.head.behaviour = RejectsLate("min relay fee not met, 100 < 141", delay = 500L)
    val run = new Run(servers, Nil, Set.empty, isNew = true, system, Timing(lookups = Seq(50.millis, 3.seconds), answer = 100.millis, lastAnswer = 200.millis))
    assertEquals(sentTo("a") :: ok :: Answer(tx.txid, Some(Error(1, "min relay fee not met, 100 < 141"))) :: Nil, run.all)
    assertEquals(Vector(1, 0, 0), servers.map(_.broadcasted.size))
  }

  // A first server has taken a tx, so it may be confirmed in spite of what a second one says
  @Test
  def reasonOfSecondServerIsTold: Unit = withNetwork("a", "b", "c") { (servers, system, _) =>
    servers(0).behaviour = Withholds
    servers(1).behaviour = Rejects("min relay fee not met, 100 < 141")
    val run = new Run(servers, Nil, Set.empty, isNew = true, system)
    assertEquals(sentTo("a") :: ok :: sentTo("b") :: notSeen(Some(Error(1, "min relay fee not met, 100 < 141"))) :: Nil, run.all)
  }

  @Test
  def serverWhichHasTxAlreadyDoesNotRejectIt: Unit = for (message <- Seq("txn-already-in-mempool", "Transaction already in block chain", "transaction already in mempool", "txn-already-known")) {
    withNetwork("a", "b", "c") { (servers, system, network) =>
      servers.head.behaviour = Rejects(s"the transaction was rejected by network rules.\n\n$message")
      network.relay(tx)
      assertEquals(sentTo("a") :: ok :: seen :: Nil, new Run(servers, Nil, Set.empty, isNew = true, system).all)
    }
  }

  // Others tell that a tx is sent, one who waits for an answer is told right away then
  @Test
  def firstServerDoesNotAnswer: Unit = for (isRelayed <- Seq(true, false)) withNetwork("a", "b", "c") { (servers, system, network) =>
    servers.head.behaviour = Silent(isRelayed)
    val resent = if (isRelayed) Nil else sentTo("b") :: Nil
    val run = new Run(servers, Nil, Set.empty, isNew = true, system, fast.copy(answer = 20.millis))
    assertEquals(sentTo("a") :: ok :: resent ::: seen :: Nil, run.all)
    assertEquals(Vector(tx), network.mempool)
  }

  @Test
  def onlyServerIsTrustedAndNobodyElseIsAsked: Unit = {
    withNetwork("a") { (servers, system, _) =>
      assertEquals(sentTo("a") :: ok :: seen :: Nil, new Run(servers, Nil, Set.empty, isNew = true, system).all)
      assertEquals(Vector(tx), servers.head.broadcasted)
    }

    // It says that a tx is sent, and then does not have it
    withNetwork("a") { (servers, system, _) =>
      servers.head.behaviour = Denies
      assertEquals(sentTo("a") :: ok :: notSeen() :: Nil, new Run(servers, Nil, Set.empty, isNew = true, system).all)
      assertEquals(Vector(tx), servers.head.broadcasted)
    }
  }

  // It is looked for first, so nobody gets it once more if it is there. An operator which had it before does not count
  @Test
  def txWhichWasSentBeforeIsLookedForFirst: Unit = {
    withNetwork("a", "b", "c") { (servers, system, network) =>
      network.relay(tx)
      assertEquals(ok :: seen :: Nil, new Run(servers, Nil, Set("a"), isNew = false, system).all)
      assertTrue(servers.forall(_.broadcasted.isEmpty))
      assertTrue(servers.head.lookedFor.isEmpty)
    }

    withNetwork("a", "b", "c", "d") { (servers, system, network) =>
      servers.head.kept = Vector(tx)
      servers.head.behaviour = Withholds
      val reports = new Run(servers.take(3), servers.drop(3), Set("a"), isNew = false, system).all
      assertEquals(sentTo("a") :: ok :: sentTo("b") :: seen :: Nil, reports)
      assertEquals(Vector(tx), network.mempool)
    }
  }

  // All operators had a tx before, so two different ones are needed: one of them could keep it all the time
  @Test
  def twoOperatorsAreNeededIfAllHadTx: Unit = {
    withNetwork("a", "b") { (servers, system, _) =>
      servers.head.kept = Vector(tx)
      servers.foreach(_.behaviour = Withholds)
      servers(1).behaviour = Rejects("min relay fee not met, 100 < 141")
      val reports = new Run(servers, Nil, Set("a", "b"), isNew = false, system).all
      assertEquals(notSeen(Some(Error(1, "min relay fee not met, 100 < 141"))), reports.last)
    }

    withNetwork("a", "b") { (servers, system, network) =>
      servers.head.behaviour = Withholds
      // A second server has got it as a last resort, and it is an honest one
      assertEquals(sentTo("a") :: ok :: sentTo("b") :: seen :: Nil, new Run(servers, Nil, Set.empty, isNew = true, system).all)
      assertEquals(Vector(tx), network.mempool)
    }
  }

  @Test
  def unreachableServersAreReplaced: Unit = withNetwork("a", "a", "b", "c", "d") { (servers, system, _) =>
    // It is known, but nobody listens there. Another one accepts connections and says nothing
    servers(2).close()
    val run = new Run(servers.take(2), servers.drop(2), Set.empty, isNew = true, system)
    assertEquals(sentTo("a") :: ok :: seen :: Nil, run.all)
  }

  @Test
  def nothingIsSentWithoutConnection: Unit = withNetwork("a", "b") { (servers, system, _) =>
    assertEquals(Answer(tx.txid, Some(ElectrumWallet.NOT_CONNECTED)) :: Nil, new Run(Nil, servers, Set.empty, isNew = true, system).all)
    assertTrue(servers.forall(_.broadcasted.isEmpty))
  }

  @Test
  def anotherTxIsNotTakenForOurs: Unit = withNetwork("a", "b") { (servers, system, _) =>
    // The same txid, but its witness is not what we have signed
    val spoiled = tx.copy(txIn = tx.txIn.map(_.copy(witness = ScriptWitness(ByteVectorOnes :: Nil))))
    assertEquals(tx.txid, spoiled.txid)
    servers(0).behaviour = Withholds
    servers(1).kept = Vector(spoiled)
    servers(1).behaviour = Rejects("txn-same-nonwitness-data-in-mempool")
    val run = new Run(servers, Nil, Set.empty, isNew = true, system)
    assertEquals(notSeen(Some(Error(1, "txn-same-nonwitness-data-in-mempool"))), run.all.last)
    assertTrue(servers(1).lookedFor.nonEmpty)
  }

  private def ByteVectorOnes = scodec.bits.ByteVector.fill(64)(1)

  @Test
  def operatorsOfServers: Unit = {
    def operator(host: String, group: Option[String] = None): String =
      ElectrumServerAddress(java.net.InetSocketAddress.createUnresolved(host, 50002), ElectrumClient.SSL.LOOSE, group).operator

    assertEquals(operator("electrum.blockstream.info"), operator("bitcoin-mainnet.blockstream.info"))
    assertEquals(operator("VPS.hsmiths.com"), operator("electrum.HSMITHS.com"))
    assertNotEquals(operator("electrum.emzy.de"), operator("electrum.acinq.co"))
    assertNotEquals(operator("10.1.2.3"), operator("10.9.2.3"))
    assertNotEquals(operator("a" * 56 + ".onion"), operator("b" * 56 + ".onion"))
    assertEquals(operator("one.example", Some("x")), operator("another.example", Some("x")))
  }

  @Test
  def listOfServersHasGroups: Unit = {
    val path = Seq("src/main/assets/servers_mainnet.json", "app/src/main/assets/servers_mainnet.json").map(new java.io.File(_)).find(_.exists).get
    val servers = ElectrumClientPool.readServerAddresses(new java.io.FileInputStream(path))
    def operator(host: String): String = servers.find(_.address.getHostString == host).get.operator
    assertEquals(1, Seq("btce.iiiiiii.biz", "eai.coincited.net", "guichet.centure.cc", "kareoke.qoppa.org").map(operator).toSet.size)
    assertTrue(servers.map(_.operator).size > 10)
  }

  // Codes were always read as zero, and one of servers in our list gives an error as a plain text
  @Test
  def errorsOfServersAreRead: Unit = {
    def error(json: String): Option[Error] = ElectrumClient.parseResponse(json).right.get.error
    assertEquals(Some(Error(-26, "dust")), error("""{"id":"1","error":{"code":-26,"message":"dust"}}"""))
    assertEquals(Some(Error(0, "missing transaction")), error("""{"id":"1","error":"missing transaction"}"""))
    assertEquals(None, error("""{"id":"1","error":null,"result":"00"}"""))
  }
}
