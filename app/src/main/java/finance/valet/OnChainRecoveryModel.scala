package finance.valet

import fr.acinq.bitcoin.{ScriptWitness, Transaction}
import scodec.bits.ByteVector
import spray.json._
import spray.json.DefaultJsonProtocol._

import scala.concurrent.{ExecutionContext, Future}
import scala.util.control.NonFatal
import scala.util.Try

case class BroadcastCandidateIdentity(backendId: String,
                                      networkId: String,
                                      candidateId: String)

case class BroadcastCandidateSnapshot(identity: BroadcastCandidateIdentity,
                                      unsignedTxBytesHash: String,
                                      signedTxBytesHash: String,
                                      totalFeeSat: Long,
                                      totalAmountSat: Long,
                                      inputIds: Vector[String],
                                      outputRows: Vector[(String, Long)],
                                      version: Long,
                                      lockTime: Long,
                                      inputSequences: Vector[Long],
                                      updatedAtMs: Long)

case class BroadcastApprovalChange(requiresFreshReview: Boolean,
                                   requiresNewSignature: Boolean,
                                   changedFields: Set[String],
                                   timestampOnlyUpdate: Boolean)

object BroadcastApprovalChange {
  def detect(previous: BroadcastCandidateSnapshot, current: BroadcastCandidateSnapshot): BroadcastApprovalChange = {
    val identityChanged = previous.identity != current.identity
    val feeChanged = previous.totalFeeSat != current.totalFeeSat
    val amountChanged = previous.totalAmountSat != current.totalAmountSat
    val inputsChanged = previous.inputIds != current.inputIds
    val outputsChanged = previous.outputRows != current.outputRows
    val versionChanged = previous.version != current.version
    val lockTimeChanged = previous.lockTime != current.lockTime
    val sequenceChanged = previous.inputSequences != current.inputSequences
    val unsignedBytesChanged = previous.unsignedTxBytesHash != current.unsignedTxBytesHash
    val signedBytesChanged = previous.signedTxBytesHash != current.signedTxBytesHash

    val changed = Set(
      if (identityChanged) Some("candidate") else None,
      if (feeChanged) Some("fee") else None,
      if (amountChanged) Some("amount") else None,
      if (inputsChanged) Some("inputs") else None,
      if (outputsChanged) Some("outputs") else None,
      if (versionChanged) Some("version") else None,
      if (lockTimeChanged) Some("locktime") else None,
      if (sequenceChanged) Some("input-sequences") else None,
      if (unsignedBytesChanged) Some("unsigned-tx-bytes") else None,
      if (signedBytesChanged) Some("signed-tx-bytes") else None
    ).flatten

    val unsignedSemanticsChanged = inputsChanged || outputsChanged || versionChanged || lockTimeChanged || sequenceChanged || unsignedBytesChanged
    val reviewChanged = identityChanged || feeChanged || amountChanged || unsignedSemanticsChanged
    val timestampOnly = changed.isEmpty && previous.updatedAtMs != current.updatedAtMs

    BroadcastApprovalChange(
      requiresFreshReview = reviewChanged,
      requiresNewSignature = unsignedSemanticsChanged,
      changedFields = changed,
      timestampOnlyUpdate = timestampOnly
    )
  }
}

object PendingBroadcastState {
  sealed trait Value { def persisted: String }
  case object Reserved extends Value { override val persisted: String = "reserved" }
  case object Unknown extends Value { override val persisted: String = "unknown" }

  def fromPersisted(raw: String): Value = raw match {
    case Reserved.persisted => Reserved
    case _ => Unknown
  }
}

case class PendingUnknownBroadcast(identity: BroadcastCandidateIdentity,
                                   txid: String,
                                   detail: Option[String],
                                   recordedAtMs: Long,
                                   state: PendingBroadcastState.Value = PendingBroadcastState.Unknown)

trait PendingUnknownStore {
  def loadAll: Either[String, Vector[PendingUnknownBroadcast]]
  def saveAll(entries: Vector[PendingUnknownBroadcast]): Boolean
  def coordinationKey: String = getClass.getName
}

final class InMemoryPendingUnknownStore extends PendingUnknownStore {
  private var state: Vector[PendingUnknownBroadcast] = Vector.empty
  override def loadAll: Either[String, Vector[PendingUnknownBroadcast]] = Right(state)
  override def saveAll(entries: Vector[PendingUnknownBroadcast]): Boolean = {
    state = entries
    true
  }
}

object OnChainSendRecoveryCoordinator {
  sealed trait GateDecision
  case object GateAllowed extends GateDecision
  case class GateBlockedByPendingUnknown(pending: PendingUnknownBroadcast) extends GateDecision
  case class GateBlockedByStoreFailure(reason: String) extends GateDecision

  sealed trait ReservationDecision
  case object ReservationAccepted extends ReservationDecision
  case class ReservationBlocked(gate: GateDecision) extends ReservationDecision

  sealed trait ReviewDecision
  case object ReviewNotRequired extends ReviewDecision
  case class ReviewRequired(requiresNewSignature: Boolean, changedFields: Set[String]) extends ReviewDecision

  sealed trait BroadcastDecision
  case object BroadcastAccepted extends BroadcastDecision
  case class BroadcastAcceptedWithWarning(reason: String) extends BroadcastDecision
  case class BroadcastRejected(rawReason: String,
                               requiredTotalFeeSat: Option[Long],
                               requiredFeeUnit: Option[String],
                               isMinRelayFee: Boolean) extends BroadcastDecision
  case class BroadcastUnknownPending(pending: PendingUnknownBroadcast) extends BroadcastDecision
  case class BroadcastStoreFailure(reason: String) extends BroadcastDecision
}

private object PendingUnknownStoreLocks {
  private[this] val locks = scala.collection.concurrent.TrieMap.empty[String, AnyRef]

  def withLock[A](store: PendingUnknownStore)(thunk: => A): A = {
    val lock = locks.getOrElseUpdate(store.coordinationKey, new Object)
    lock.synchronized(thunk)
  }
}

class OnChainSendRecoveryCoordinator(store: PendingUnknownStore,
                                     nowMs: () => Long = () => System.currentTimeMillis) {
  import OnChainSendRecoveryCoordinator._
  import PendingBroadcastState._
  import fr.acinq.eclair.blockchain.BroadcastResult

  private[this] var storeFailed: Option[String] = None

  private def withStoreLock[A](thunk: => A): A = PendingUnknownStoreLocks.withLock(store)(thunk)

  private def sameWalletNetwork(a: BroadcastCandidateIdentity, b: BroadcastCandidateIdentity): Boolean =
    a.backendId == b.backendId && a.networkId == b.networkId

  private def sameWalletNetworkTxid(entry: PendingUnknownBroadcast,
                                    identity: BroadcastCandidateIdentity,
                                    txid: String): Boolean =
    sameWalletNetwork(entry.identity, identity) && entry.txid == txid

  private def persist(entries: Vector[PendingUnknownBroadcast], failure: String): Either[String, Unit] = {
    if (store.saveAll(entries)) {
      storeFailed = None
      Right(())
    } else {
      storeFailed = Some(failure)
      Left(failure)
    }
  }

  private def readEntries(failurePrefix: String): Either[String, Vector[PendingUnknownBroadcast]] = {
    store.loadAll.left.map { reason =>
      val failure = s"$failurePrefix: $reason"
      storeFailed = Some(failure)
      failure
    }
  }

  def gateNewAttempt(identity: BroadcastCandidateIdentity): GateDecision = {
    withStoreLock {
      storeFailed match {
        case Some(reason) => GateBlockedByStoreFailure(reason)
        case None =>
          readEntries("failed to load pending unknown state") match {
            case Left(reason) => GateBlockedByStoreFailure(reason)
            case Right(entries) =>
              entries.find(pending => sameWalletNetwork(pending.identity, identity)) match {
                case Some(pending) => GateBlockedByPendingUnknown(pending)
                case None => GateAllowed
              }
          }
      }
    }
  }

  def reserveBroadcastBoundary(identity: BroadcastCandidateIdentity,
                               txid: String): ReservationDecision = {
    withStoreLock {
      gateNewAttempt(identity) match {
        case GateAllowed =>
          readEntries("failed to load pending unknown state") match {
            case Left(reason) => ReservationBlocked(GateBlockedByStoreFailure(reason))
            case Right(entries) =>
              val pending = PendingUnknownBroadcast(identity, txid, detail = None, recordedAtMs = nowMs(), state = Reserved)
              val existing = entries.filterNot(p => sameWalletNetworkTxid(p, identity, txid))
              persist(existing :+ pending, s"failed to reserve pending unknown for ${identity.backendId}/${identity.networkId}/$txid") match {
                case Right(_) => ReservationAccepted
                case Left(reason) => ReservationBlocked(GateBlockedByStoreFailure(reason))
              }
          }

        case blocked => ReservationBlocked(blocked)
      }
    }
  }

  def clearPendingUnknown(identity: BroadcastCandidateIdentity): Boolean = {
    withStoreLock {
      readEntries("failed to load pending unknown state") match {
        case Left(_) => false
        case Right(entries) =>
          val kept = entries.filterNot(pending => sameWalletNetwork(pending.identity, identity))
          persist(kept, s"failed to clear pending unknown for ${identity.backendId}/${identity.networkId}").isRight
      }
    }
  }

  def reviewCandidateUpdate(previous: BroadcastCandidateSnapshot,
                            current: BroadcastCandidateSnapshot): ReviewDecision = {
    val change = BroadcastApprovalChange.detect(previous, current)
    if (change.requiresFreshReview) ReviewRequired(change.requiresNewSignature, change.changedFields)
    else ReviewNotRequired
  }

  def handleBroadcastResult(identity: BroadcastCandidateIdentity,
                            txid: String,
                            result: BroadcastResult): BroadcastDecision = result match {
    case BroadcastResult.Sent =>
      withStoreLock {
        readEntries("failed to load pending unknown state") match {
          case Left(reason) => BroadcastAcceptedWithWarning(reason)
          case Right(entries) =>
            val kept = entries.filterNot(pending => sameWalletNetworkTxid(pending, identity, txid))
            persist(kept, s"failed to persist sent state for ${identity.backendId}/${identity.networkId}/$txid") match {
              case Right(_) => BroadcastAccepted
              case Left(reason) => BroadcastAcceptedWithWarning(reason)
            }
        }
      }

    case rejected: BroadcastResult.ExplicitRejected =>
      withStoreLock {
        readEntries("failed to load pending unknown state") match {
          case Right(entries) =>
            val kept = entries.filterNot(pending => sameWalletNetworkTxid(pending, identity, txid))
            persist(kept, s"failed to clear rejected state for ${identity.backendId}/${identity.networkId}/$txid")
          case Left(_) =>
        }
      }
      BroadcastRejected(
        rawReason = rejected.redactedReason,
        requiredTotalFeeSat = rejected.requiredTotalFeeSat,
        requiredFeeUnit = rejected.requiredFeeUnit,
        isMinRelayFee = rejected.rejectionType.contains("min-relay-fee")
      )

    case unknown: BroadcastResult.UnknownOutcome =>
      withStoreLock {
        readEntries("failed to load pending unknown state") match {
          case Left(reason) => BroadcastStoreFailure(reason)
          case Right(entries) =>
            val pending = PendingUnknownBroadcast(identity, txid, unknown.detail, nowMs(), state = Unknown)
            val existing = entries.filterNot(p => sameWalletNetworkTxid(p, identity, txid))
            persist(existing :+ pending, s"failed to persist unknown state for ${identity.backendId}/${identity.networkId}/$txid") match {
              case Right(_) => BroadcastUnknownPending(pending)
              case Left(reason) => BroadcastStoreFailure(reason)
            }
        }
      }
  }
}

object UnsignedIntentFingerprint {
  def of(tx: Transaction): String = {
    val canonicalUnsigned = tx.copy(txIn = tx.txIn.map(_.copy(signatureScript = ByteVector.empty, witness = ScriptWitness.empty)))
    canonicalUnsigned.hash.toHex
  }
}

object PendingUnknownBroadcastCodec {
  sealed trait DecodeResult
  case class Decoded(entries: Vector[PendingUnknownBroadcast]) extends DecodeResult
  case class Malformed(reason: String) extends DecodeResult

  val EntriesKey = "pendingUnknownBroadcastEntries"
  val BackendKey = "pendingUnknownBroadcastBackend"
  val NetworkKey = "pendingUnknownBroadcastNetwork"
  val CandidateKey = "pendingUnknownBroadcastCandidate"
  val TxidKey = "pendingUnknownBroadcastTxid"
  val DetailKey = "pendingUnknownBroadcastDetail"
  val RecordedAtKey = "pendingUnknownBroadcastAt"
  val StateKey = "pendingUnknownBroadcastState"

  def encode(entries: Vector[PendingUnknownBroadcast]): String = JsArray(entries.map(encodeEntry).toVector).compactPrint

  def decode(raw: String): Vector[PendingUnknownBroadcast] = decodeResult(raw) match {
    case Decoded(entries) => entries
    case _: Malformed => Vector.empty
  }

  def decodeResult(raw: String): DecodeResult = {
    val parsed: Either[String, JsValue] = Try(raw.parseJson) match {
      case scala.util.Success(value) => Right(value)
      case scala.util.Failure(error) => Left(error.getMessage)
    }
    parsed match {
      case Left(error) => Malformed(s"invalid json: $error")
      case Right(JsArray(values)) =>
        val decoded = values.zipWithIndex.foldLeft[Either[String, Vector[PendingUnknownBroadcast]]](Right(Vector.empty)) {
          case (Right(acc), (value, index)) =>
            decodeEntryEither(value) match {
              case Right(entry) => Right(acc :+ entry)
              case Left(reason) => Left(s"entry[$index] $reason")
            }
          case (left @ Left(_), _) => left
        }
        decoded match {
          case Right(entries) => Decoded(entries)
          case Left(reason) => Malformed(reason)
        }
      case Right(other) => Malformed(s"expected array, got ${other.getClass.getSimpleName}")
    }
  }

  def decodeLegacy(backend: Option[String],
                   network: Option[String],
                   candidate: Option[String],
                   txid: Option[String],
                   detail: Option[String],
                   recordedAtMs: Long,
                   stateRaw: Option[String]): Vector[PendingUnknownBroadcast] = {
    (for {
      backendId <- backend
      networkId <- network
      candidateId <- candidate
      txidValue <- txid
    } yield PendingUnknownBroadcast(
      identity = BroadcastCandidateIdentity(backendId, networkId, candidateId),
      txid = txidValue,
      detail = detail.filter(_.nonEmpty),
      recordedAtMs = recordedAtMs,
      state = PendingBroadcastState.fromPersisted(stateRaw.getOrElse(PendingBroadcastState.Unknown.persisted))
    )).toVector
  }

  private def encodeEntry(entry: PendingUnknownBroadcast): JsValue = JsObject(
    BackendKey -> JsString(entry.identity.backendId),
    NetworkKey -> JsString(entry.identity.networkId),
    CandidateKey -> JsString(entry.identity.candidateId),
    TxidKey -> JsString(entry.txid),
    DetailKey -> entry.detail.filter(_.nonEmpty).map(JsString(_)).getOrElse(JsNull),
    RecordedAtKey -> JsNumber(entry.recordedAtMs),
    StateKey -> JsString(entry.state.persisted)
  )

  private def decodeEntryEither(value: JsValue): Either[String, PendingUnknownBroadcast] = Try {
    val obj = value.asJsObject
    val backendId = obj.fields.get(BackendKey) match {
      case Some(JsString(text)) if text.nonEmpty => text
      case _ => throw new IllegalArgumentException(s"missing or invalid '$BackendKey'")
    }
    val networkId = obj.fields.get(NetworkKey) match {
      case Some(JsString(text)) if text.nonEmpty => text
      case _ => throw new IllegalArgumentException(s"missing or invalid '$NetworkKey'")
    }
    val candidateId = obj.fields.get(CandidateKey) match {
      case Some(JsString(text)) if text.nonEmpty => text
      case _ => throw new IllegalArgumentException(s"missing or invalid '$CandidateKey'")
    }
    val txidValue = obj.fields.get(TxidKey) match {
      case Some(JsString(text)) if text.nonEmpty => text
      case _ => throw new IllegalArgumentException(s"missing or invalid '$TxidKey'")
    }
    val detail = obj.fields.get(DetailKey) match {
      case Some(JsString(text)) if text.nonEmpty => Some(text)
      case Some(JsNull) | None => None
      case _ => throw new IllegalArgumentException(s"invalid '$DetailKey'")
    }
    val recordedAtMs = obj.fields.get(RecordedAtKey) match {
      case Some(JsNumber(value)) if value.isValidLong => value.toLong
      case _ => throw new IllegalArgumentException(s"missing or invalid '$RecordedAtKey'")
    }
    val state = obj.fields.get(StateKey) match {
      case Some(JsString(raw)) => PendingBroadcastState.fromPersisted(raw)
      case Some(_) => throw new IllegalArgumentException(s"invalid '$StateKey'")
      case None => PendingBroadcastState.Unknown
    }

    PendingUnknownBroadcast(
      identity = BroadcastCandidateIdentity(backendId, networkId, candidateId),
      txid = txidValue,
      detail = detail,
      recordedAtMs = recordedAtMs,
      state = state
    )
  } match {
    case scala.util.Success(entry) => Right(entry)
    case scala.util.Failure(error) => Left(error.getMessage)
  }
}

object AsyncBroadcastDispatcher {
  import OnChainSendRecoveryCoordinator._
  import fr.acinq.eclair.blockchain.BroadcastResult

  def start(reservation: ReservationDecision,
            sendFuture: => Future[BroadcastResult],
            toDecision: BroadcastResult => BroadcastDecision,
            onBlocked: ReservationDecision => Unit,
            onDecision: BroadcastDecision => Unit)
           (implicit ec: ExecutionContext): Unit = reservation match {
    case ReservationAccepted =>
      val started: Future[BroadcastResult] =
        try sendFuture
        catch {
          case NonFatal(error) => Future.successful(BroadcastResult.fromThrowable(error))
        }

      started
        .recover { case error => BroadcastResult.fromThrowable(error) }
        .map { result =>
          try toDecision(result)
          catch {
            case NonFatal(error) =>
              result match {
                case BroadcastResult.Sent => BroadcastAcceptedWithWarning(s"failed to map sent broadcast result: ${error.getMessage}")
                case _ => BroadcastStoreFailure(s"failed to map broadcast result: ${error.getMessage}")
              }
          }
        }
        .foreach(onDecision)

    case blocked => onBlocked(blocked)
  }

  def isAccepted(decision: BroadcastDecision): Boolean = decision match {
    case OnChainSendRecoveryCoordinator.BroadcastAccepted => true
    case _: OnChainSendRecoveryCoordinator.BroadcastAcceptedWithWarning => true
    case _ => false
  }
}

object LiveApprovalController {
  sealed trait CandidateAction
  case object KeepApproval extends CandidateAction
  case object RequireReviewOnly extends CandidateAction
  case object RequireReviewAndResign extends CandidateAction

  def actionFor(coordinator: OnChainSendRecoveryCoordinator,
                previous: Option[BroadcastCandidateSnapshot],
                current: BroadcastCandidateSnapshot): CandidateAction = {
    previous match {
      case None => KeepApproval
      case Some(prev) =>
        coordinator.reviewCandidateUpdate(prev, current) match {
          case OnChainSendRecoveryCoordinator.ReviewNotRequired => KeepApproval
          case OnChainSendRecoveryCoordinator.ReviewRequired(requiresNewSignature, _) if requiresNewSignature => RequireReviewAndResign
          case OnChainSendRecoveryCoordinator.ReviewRequired(_, _) => RequireReviewOnly
        }
    }
  }

  def apply(action: CandidateAction,
            onApprove: () => Unit,
            onEdit: () => Unit,
            onResign: () => Unit): Unit = action match {
    case KeepApproval => onApprove()
    case RequireReviewOnly => onEdit()
    case RequireReviewAndResign => onResign()
  }

  def runIfCurrentGeneration(callbackGeneration: Long,
                             currentGeneration: Long,
                             onStale: () => Unit,
                             onLive: () => Unit): Boolean = {
    if (callbackGeneration == currentGeneration) {
      onLive()
      true
    } else {
      onStale()
      false
    }
  }
}
