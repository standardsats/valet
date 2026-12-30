package fr.acinq.eclair.blockchain.electrum

import akka.actor.{Actor, ActorRef, OneForOneStrategy, Props, SupervisorStrategy, Terminated}
import fr.acinq.bitcoin.{ByteVector32, Transaction}
import fr.acinq.eclair.blockchain.BroadcastResult
import fr.acinq.eclair.blockchain.bitcoind.rpc.Error
import fr.acinq.eclair.blockchain.electrum.BroadcastCheck._
import fr.acinq.eclair.blockchain.electrum.ElectrumClientPool._
import immortan.crypto.Tools._

import scala.concurrent.ExecutionContext
import scala.concurrent.duration._
import scala.util.Random


// Sends a tx and finds out if a network has it: a server which gets a tx may keep it and say that it is sent.
// So other servers which did not get this tx from us are asked for it: they can not make it up without our signature.
// If they do not have it then the same signed tx goes through one more server, it can not be paid twice this way.
// A payment is a single tx which goes to one server first. Txs of channels have deadlines, so these go to all connected servers at once (`toAll`),
// there may be hundreds of them, so they are looked for together: otherwise each of them would need connections of its own.
class BroadcastCheck(txs: List[Transaction], sentBefore: Set[String], isNew: Boolean, toAll: Boolean, pool: ActorRef, timing: Timing)(implicit ec: ExecutionContext) extends Actor {
  require(toAll || txs.size == 1, "Only txs of channels are checked together")

  // Others are not known to have these yet
  private var left: Map[ByteVector32, Transaction] = txs.map(tx => tx.txid -> tx).toMap

  // Operators of servers which got this tx from us, now or before: an answer of such a server proves nothing
  private var sentTo: Set[String] = sentBefore
  // Operators of servers which have returned a tx, only used once there is no server left which did not get it from us
  private var holders: Map[ByteVector32, Set[String]] = Map.empty.withDefaultValue(Set.empty)

  private var round: Int = if (isNew) FIRST_SERVER else LOOKUP_ONLY
  private var targets: List[Connection] = Nil
  private var isTargetWanted: Boolean = false
  private var lastSentRound: Int = LOOKUP_ONLY
  // A server which has said that a tx is sent in a first round
  private var firstTaker: Option[Connection] = None
  private var isAnswered: Boolean = false
  // Why a tx may not get to a network, as a server says it
  private var lastErrors: Map[ByteVector32, Error] = Map.empty

  // Our own connections, these are needed when every server of a pool has got this tx from us or is of the same operator
  private var extras: Map[ActorRef, ElectrumServerAddress] = Map.empty
  private var readyExtras: Set[ActorRef] = Set.empty
  private var extrasLeft: Int = MAX_EXTRA_CONNECTIONS

  // Servers which we have talked to, kept to know whose answer it is
  private var known: Map[ActorRef, ElectrumServerAddress] = Map.empty
  private var allServers: Set[ElectrumServerAddress] = Set.empty

  override def supervisorStrategy: SupervisorStrategy = OneForOneStrategy(loggingEnabled = false) { case _ => SupervisorStrategy.stop }

  override def preStart: Unit = ask(StartRound(round))

  def receive: Receive = {
    // Connections come and go, so these are asked for each time
    case step: Step => if (step.round == round) ask(step)

    case Connections(master, others, servers, step: Step) if step.round == round =>
      val connections = Connections(master, others ::: readyConnections, servers, step)

      step match {
        case _: StartRound => startRound(connections)
        case _: Lookup => lookup(connections)
        case _: EndRound => endRound
      }

    case NoAnswer => reportAnswer(None)

    case ElectrumClient.BroadcastTransactionResponse(tx, errorOpt) if targets.exists(_.client == sender) =>
      val problemOpt = errorOpt.filterNot(error => isTaken(error.message))
      for (problem <- problemOpt) lastErrors += tx.txid -> problem

      problemOpt match {
        // A server may be a block behind others or not have a parent tx yet, so a tx of a channel is looked for all the same
        case Some(error) if !toAll && BroadcastResult.fromError(error).isInstanceOf[BroadcastResult.ExplicitRejected] => rejected(error)
        // Other errors do not tell if a tx has been sent
        case Some(_) => reportAnswer(None)
        case None =>
          if (round == FIRST_SERVER && !toAll) firstTaker = targets.headOption
          reportAnswer(None)
          if (isOnlyServer) sender ! ElectrumClient.GetTransaction(tx.txid)
      }

    case ElectrumClient.GetTransactionResponse(tx, _) if left.get(tx.txid).contains(tx) =>
      for (server <- known.get(sender)) {
        holders += tx.txid -> (holders(tx.txid) + server.operator)
        val isIndependent = !sentTo.contains(server.operator)
        if (isIndependent || !hasIndependentServers && holders(tx.txid).size >= holdersNeeded) seen(tx.txid)
      }

    case ElectrumClient.ElectrumReady(_, _, _) if extras.contains(sender) && !readyExtras.contains(sender) =>
      readyExtras += sender
      askAgain

    case CloseUnlessReady(client) => if (!readyExtras.contains(client)) context stop client

    case Terminated(client) =>
      extras -= client
      readyExtras -= client
      // An unreachable server is replaced with a next one
      askAgain
  }

  private def ask(step: Step): Unit = pool ! GetConnections(step)

  private def askAgain: Unit = ask(if (isTargetWanted) StartRound(round) else Lookup(round))

  private def later(delay: FiniteDuration, message: Any): Unit = context.system.scheduler.scheduleOnce(delay, self, message)

  private def readyConnections: List[Connection] = for (client <- readyExtras.toList) yield Connection(client, extras(client))

  private def hasExtras: Boolean = extras.values.exists(server => !sentTo.contains(server.operator))

  private def operators: Set[String] = allServers.map(_.operator)

  // This is a server which a user has set, or the only one of a chain: there is nobody else to ask, so it is trusted
  private def isOnlyServer: Boolean = operators.size < 2

  private def hasIndependentServers: Boolean = !isOnlyServer && (operators -- sentTo).nonEmpty

  // At least one of two different operators must be honest, the same as when an independent one is asked
  private def holdersNeeded: Int = if (isOnlyServer) 1 else 2

  private def remember(connections: Connections): Unit = {
    known ++= connections.all.map(connection => connection.client -> connection.server)
    allServers = connections.servers
  }

  private def startRound(connections: Connections): Unit = {
    remember(connections)
    round match {
      case LOOKUP_ONLY =>
        lookup(connections)
        later(timing.lookups.head, Lookup(round))
        later(timing.lookups.head + timing.lastAnswer, EndRound(round))

      case FIRST_SERVER => connections.master match {
        case Some(_) if toAll => send(connections.all, connections)
        case Some(master) => send(master :: Nil, connections)
        case None if isNew && !toAll => reportAnswer(ElectrumWallet.NOT_CONNECTED.asSome)
        case None => giveUp
      }

      // This may be asked for more than once while a server is being looked for
      case _ if lastSentRound == round =>

      case _ =>
        val others = connections.all.filterNot(connection => targets.exists(_.server.operator == connection.server.operator))
        others.find(connection => !sentTo.contains(connection.server.operator)) match {
          case Some(connection) => send(connection :: Nil, connections)
          case None if hasIndependentServers && extrasLeft > 0 =>
            isTargetWanted = true
            if (!hasExtras) openExtra(connections)
          case None => others.headOption match {
            case Some(connection) => send(connection :: Nil, connections)
            case None => giveUp
          }
        }
    }
  }

  private def send(to: List[Connection], connections: Connections): Unit = {
    isTargetWanted = false
    lastSentRound = round
    targets = to
    sentTo ++= to.map(_.server.operator)
    remember(connections)

    // Parents go before their children, as these were given to us
    for (tx <- txs if left contains tx.txid; connection <- to) {
      context.parent ! SentTo(tx.txid, connection.server.operator)
      connection.client ! ElectrumClient.BroadcastTransaction(tx)
    }

    later(timing.answer, NoAnswer)
    for (delay <- timing.lookups) later(delay, Lookup(round))
    later(timing.lookups.last + timing.lastAnswer, EndRound(round))
    openExtraIfNeeded(connections)
  }

  private def lookup(connections: Connections): Unit = {
    remember(connections)
    val independent = connections.all.filterNot(connection => sentTo contains connection.server.operator)
    val asked = if (hasIndependentServers) independent else connections.all
    for (connection <- asked; txid <- left.keys) connection.client ! ElectrumClient.GetTransaction(txid)
    openExtraIfNeeded(connections)
  }

  private def openExtraIfNeeded(connections: Connections): Unit = {
    val isAnybodyIndependent = connections.all.exists(connection => !sentTo.contains(connection.server.operator))
    if (hasIndependentServers && !isAnybodyIndependent && !hasExtras) openExtra(connections)
  }

  private def openExtra(connections: Connections): Unit = {
    val used = sentTo ++ connections.all.map(_.server.operator) ++ extras.values.map(_.operator)
    val candidates = connections.servers.filterNot(used contains _.operator).toSeq

    if (extrasLeft > 0) for (server <- Random.shuffle(candidates).headOption) {
      val client = context actorOf Props(classOf[ElectrumClient], server.address, server.ssl, ec)
      client ! ElectrumClient.AddStatusListener(self)
      extras += client -> server
      extrasLeft -= 1
      context watch client
      later(timing.answer, CloseUnlessReady(client))
    }
  }

  private def rejected(error: Error): Unit = round match {
    // Nobody has taken it, so it is as if it was not sent at all
    case FIRST_SERVER if isNew => reportAnswer(Some(error))
    // Another server has taken it before, so it may still be out there
    case FIRST_SERVER => endRound
    case _ => giveUp
  }

  private def endRound: Unit = {
    val isLast = round == SECOND_SERVER || round == FIRST_SERVER && isOnlyServer
    if (isLast) giveUp else {
      round += 1
      ask(StartRound(round))
    }
  }

  // One who sends a payment waits for this one only, not for a result of a check. Nobody waits for txs of channels
  // A server may refuse a tx after it was taken as a silent one: this is told too, otherwise coins of a tx which nobody has would stay reserved
  private def reportAnswer(error: Option[Error]): Unit = {
    if (!toAll && (!isAnswered || error.isDefined)) context.parent ! Answer(txs.head.txid, error)
    isAnswered = true
    if (error.isDefined) context stop self
  }

  private def seen(txid: ByteVector32): Unit = {
    // Others may have a tx before a server which has got it from us gives an answer
    reportAnswer(None)
    // Others have it only after it was sent through a second server, so a first one kept it
    if (round == SECOND_SERVER) for (taker <- firstTaker) pool ! ReplaceMaster(taker.client)
    context.parent ! Result(txid, isSeen = true, None)
    left -= txid
    if (left.isEmpty) context stop self
  }

  private def giveUp: Unit = {
    reportAnswer(None)
    for (txid <- left.keys) context.parent ! Result(txid, isSeen = false, lastErrors get txid)
    context stop self
  }
}

object BroadcastCheck {
  // When servers are asked for a tx after it is sent, how long an answer to a broadcast and to a last question is waited for
  case class Timing(lookups: Seq[FiniteDuration], answer: FiniteDuration, lastAnswer: FiniteDuration)

  val DEFAULT_TIMING: Timing = Timing(lookups = Seq(2.seconds, 5.seconds, 10.seconds, 20.seconds, 30.seconds), answer = 10.seconds, lastAnswer = 5.seconds)

  final val MAX_EXTRA_CONNECTIONS = 5

  // A tx which was sent before may be in a network already, so it is looked for before it is sent again
  final val LOOKUP_ONLY = 0
  final val FIRST_SERVER = 1
  final val SECOND_SERVER = 2

  private sealed trait Step { def round: Int }
  private case class StartRound(round: Int) extends Step
  private case class EndRound(round: Int) extends Step
  private case class Lookup(round: Int) extends Step

  private case object NoAnswer
  private case class CloseUnlessReady(client: ActorRef)

  // These go to one who has started a check
  sealed trait Report { def txid: ByteVector32 }
  case class SentTo(txid: ByteVector32, operator: String) extends Report
  // A first server has taken a tx, or it is not known if it has. An error is only given when a tx is not sent, a check is over then
  // If it was not known at first then an error may come after an answer without it
  case class Answer(txid: ByteVector32, error: Option[Error]) extends Report
  case class Result(txid: ByteVector32, isSeen: Boolean, error: Option[Error]) extends Report

  // A server has this tx already, which is not a reason to take it as rejected
  def isTaken(errorMessage: String): Boolean = {
    val message = errorMessage.toLowerCase
    val isInMempool = message.contains("already in mempool") || message.contains("already-in-mempool") || message.contains("already-known")
    isInMempool || ElectrumWatcher.isInChain(errorMessage)
  }
}
