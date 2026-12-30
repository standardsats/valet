package fr.acinq.eclair

import akka.actor.Actor
import fr.acinq.bitcoin._
import fr.acinq.eclair.blockchain.bitcoind.rpc.{Error, JsonRPCResponse}
import fr.acinq.eclair.blockchain.electrum.ElectrumClient
import fr.acinq.eclair.blockchain.electrum.ElectrumClient.{SSL, computeScriptHash, makeRequest, parseJsonResponse}
import fr.acinq.eclair.blockchain.electrum.ElectrumClientPool.ElectrumServerAddress
import org.json4s.JsonAST._
import org.json4s.native.JsonMethods
import scodec.bits.ByteVector

import java.io.{BufferedReader, InputStreamReader, PrintWriter}
import java.net.{InetAddress, InetSocketAddress, ServerSocket, Socket}
import scala.util.Try

object TestElectrumNetwork {
  sealed trait Behaviour
  // Gives a tx to all other servers
  case object Honest extends Behaviour
  // Says that a tx is sent, but does not give it to others
  case object Withholds extends Behaviour
  // Says that a tx is sent and forgets it at once, so it does not list this tx either
  case object Discards extends Behaviour
  // Says that there is no such tx even if it has one
  case object Denies extends Behaviour
  case class Rejects(message: String) extends Behaviour
  // Refuses a tx, but one who sends it does not wait that long
  case class RejectsLate(message: String, delay: Long) extends Behaviour
  // Never answers to a broadcast, but gives a tx to others if `isRelayed`
  case class Silent(isRelayed: Boolean) extends Behaviour
}

// Servers which speak Electrum protocol. What an honest server gets is in a mempool of all of them, and what a dishonest one gets is only known to its operator
class TestElectrumNetwork(tip: BlockHeader, tipHeight: Int, @volatile var mined: Map[Transaction, Int]) {
  import TestElectrumNetwork._

  @volatile var mempool: Vector[Transaction] = Vector.empty
  @volatile var servers: Vector[Server] = Vector.empty

  def addServer(operator: String): Server = synchronized {
    val server = new Server(operator)
    servers :+= server
    server
  }

  // Only one of txs which spend the same coins may be in a mempool, and those which depend on a replaced one leave it too
  private def withTx(txs: Vector[Transaction], tx: Transaction): Vector[Transaction] = {
    def withoutChildren(left: Vector[Transaction], gone: Vector[Transaction]): Vector[Transaction] = {
      val (children, others) = left.partition(_.txIn.exists(txIn => gone.exists(_.txid == txIn.outPoint.txid)))
      if (children.isEmpty) others else withoutChildren(others, children)
    }

    val (replaced, left) = txs.partition(other => other.txIn.map(_.outPoint).exists(tx.txIn.map(_.outPoint).contains))
    if (txs contains tx) txs else withoutChildren(left, replaced) :+ tx
  }

  def relay(tx: Transaction): Unit = synchronized {
    mempool = withTx(mempool, tx)
  }

  def update(change: => Unit): Unit = {
    synchronized(change)
    servers.foreach(_.notifySubscribers())
  }

  def close(): Unit = servers.foreach(_.close())

  class Server(val operator: String) {
    @volatile var behaviour: Behaviour = Honest
    // This one is only known to servers of the same operator
    @volatile var kept: Vector[Transaction] = Vector.empty
    @volatile var broadcasted: Vector[Transaction] = Vector.empty
    @volatile var lookedFor: Vector[String] = Vector.empty
    @volatile var proven: Vector[String] = Vector.empty
    @volatile var connections: Vector[Connection] = Vector.empty

    // An address is loopback for all of them, so an operator is given explicitly
    private val listener = new ServerSocket(0, 50, InetAddress.getByName("127.0.0.1"))
    val address: ElectrumServerAddress = ElectrumServerAddress(InetSocketAddress.createUnresolved("127.0.0.1", listener.getLocalPort), SSL.DECIDE, Some(operator))
    run(while (true) { val socket = listener.accept; run(new Connection(socket).serve()) })

    private def run(work: => Unit): Unit = {
      val thread = new Thread(new Runnable { def run(): Unit = Try(work) })
      thread.setDaemon(true)
      thread.start()
    }

    private def unconfirmed: Vector[Transaction] = servers.filter(_.operator == operator).flatMap(_.kept).foldLeft(mempool)(withTx)

    private def txs: Vector[(Transaction, Int)] = mined.toVector ++ unconfirmed.map(_ -> 0)

    def history(scriptHash: ByteVector32): Vector[(Transaction, Int)] = {
      val outputs = for ((tx, _) <- txs; (out, idx) <- tx.txOut.zipWithIndex if computeScriptHash(out.publicKeyScript) == scriptHash) yield OutPoint(tx, idx)
      txs.filter { case (tx, _) => outputs.exists(_.txid == tx.txid) || tx.txIn.exists(outputs contains _.outPoint) }
    }

    def status(scriptHash: ByteVector32): JValue = history(scriptHash).map { case (tx, height) => s"${tx.txid.toHex}:$height:" }.mkString match {
      case items if items.nonEmpty => JString(Crypto.sha256(ByteVector view items.getBytes).toHex)
      case _ => JNull
    }

    // None is for no answer at all
    def call(method: String, params: Seq[String]): Option[Either[String, JValue]] = (method, params) match {
      case ("server.version", _) => Some(Right(JArray(JString("test") :: JString("1.4") :: Nil)))
      case ("server.ping", _) => Some(Right(JNull))
      case ("blockchain.headers.subscribe", _) => Some(Right(JObject("height" -> JInt(tipHeight), "hex" -> JString(BlockHeader.write(tip).toHex))))
      case ("blockchain.scripthash.subscribe", Seq(scriptHash)) => Some(Right(status(ByteVector32 fromValidHex scriptHash)))
      case ("blockchain.transaction.get_merkle", Seq(txid, height)) =>
        TestElectrumNetwork.this.synchronized { proven :+= txid }
        Some(Right(JObject("merkle" -> JArray(Nil), "block_height" -> JInt(height.toInt), "pos" -> JInt(0))))

      case ("blockchain.scripthash.get_history", Seq(scriptHash)) =>
        val items = for ((tx, height) <- history(ByteVector32 fromValidHex scriptHash)) yield JObject("tx_hash" -> JString(tx.txid.toHex), "height" -> JInt(height))
        Some(Right(JArray(items.toList)))

      case ("blockchain.transaction.get", Seq(txid)) =>
        TestElectrumNetwork.this.synchronized { lookedFor :+= txid }
        val known = txs.map(_._1).find(tx => tx.txid.toHex == txid && (behaviour != Denies || mined.contains(tx)))
        Some(known.map(tx => JString(tx.toString)).toRight("No such mempool or blockchain transaction"))

      case ("blockchain.transaction.broadcast", Seq(hex)) =>
        val tx = Transaction.read(hex)
        val ok = Some(Right(JString(tx.txid.toHex)))
        TestElectrumNetwork.this.synchronized { broadcasted :+= tx }

        behaviour match {
          case Honest | Denies =>
            update(relay(tx))
            ok
          case Withholds =>
            update { kept = withTx(kept, tx) }
            ok
          case Discards => ok
          case Rejects(message) => Some(Left(message))
          case RejectsLate(message, delay) =>
            Thread sleep delay
            Some(Left(message))
          case Silent(isRelayed) =>
            if (isRelayed) update(relay(tx))
            None
        }
    }

    def notifySubscribers(): Unit = connections.foreach(connection => Try(connection.notifySubscriber()))

    def close(): Unit = {
      listener.close()
      connections.foreach(connection => Try(connection.socket.close()))
    }

    class Connection(val socket: Socket) {
      private val out = new PrintWriter(socket.getOutputStream, true)
      private var statuses: Map[String, JValue] = Map.empty

      private def write(fields: (String, JValue)*): Unit = out.synchronized { out.print(JsonMethods.compact(JsonMethods.render(JObject(fields.toList))) + "\n"); out.flush() }

      def notifySubscriber(): Unit = synchronized {
        for ((scriptHash, status0) <- statuses) {
          val status1 = status(ByteVector32 fromValidHex scriptHash)
          statuses += scriptHash -> status1
          if (status0 != status1) write("method" -> JString("blockchain.scripthash.subscribe"), "params" -> JArray(JString(scriptHash) :: status1 :: Nil))
        }
      }

      def serve(): Unit = {
        Server.this.synchronized { connections :+= this }
        val in = new BufferedReader(new InputStreamReader(socket.getInputStream))

        for (line <- Iterator.continually(in.readLine).takeWhile(_ != null)) {
          val json = JsonMethods.parse(line)
          val JString(method) = json \ "method"
          val JArray(params) = json \ "params"
          val args = params.collect { case JString(value) => value case JInt(value) => value.toString }
          val answer = call(method, args)

          synchronized {
            if (method == "blockchain.scripthash.subscribe") for (Right(status) <- answer) statuses += args.head -> status
            answer foreach {
              case Right(result) => write("id" -> (json \ "id"), "result" -> result)
              case Left(message) => write("id" -> (json \ "id"), "error" -> JObject("code" -> JInt(1), "message" -> JString(message)))
            }
          }
        }
      }
    }

    // The same server without a connection, so it is given to a check as one which we are connected to
    class Client extends Actor {
      def receive: Receive = { case request: ElectrumClient.Request =>
        val json = makeRequest(request, "0")
        for (answer <- call(json.method, json.params.map(_.toString)))
          sender ! parseJsonResponse(request, JsonRPCResponse(answer.right.getOrElse(JNull), answer.left.toOption.map(Error(1, _)), "0"))
      }
    }
  }
}
