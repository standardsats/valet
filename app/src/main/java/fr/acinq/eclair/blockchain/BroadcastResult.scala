package fr.acinq.eclair.blockchain

import fr.acinq.eclair.blockchain.bitcoind.rpc.Error

import java.util.concurrent.TimeoutException

sealed trait BroadcastResult {
  def isAccepted: Boolean

  // Unknown means we do not know if tx propagated. Caller must avoid immediate second payment attempt.
  def mustNotAutoRetry: Boolean = this match {
    case _: BroadcastResult.UnknownOutcome => true
    case _ => false
  }
}

object BroadcastResult {
  // A server has taken a tx or a wallet keeps it to send it again: see SentTx for whether a network has it
  case object Sent extends BroadcastResult { override val isAccepted: Boolean = true }

  // Nobody has got this tx and it is not going to be sent later, so it is safe to try again
  case object NotSent extends BroadcastResult { override val isAccepted: Boolean = false }

  case class ExplicitRejected(rawReason: String,
                              redactedReason: String,
                              rejectionType: Option[String] = None,
                              requiredTotalFeeSat: Option[Long] = None,
                              requiredFeeUnit: Option[String] = None) extends BroadcastResult {
    override val isAccepted: Boolean = false
  }

  sealed trait UnknownKind
  object UnknownKind {
    case object Timeout extends UnknownKind
    case object Disconnected extends UnknownKind
    case object Transport extends UnknownKind
    case object UnexpectedResponse extends UnknownKind
  }

  case class UnknownOutcome(kind: UnknownKind,
                            detail: Option[String]) extends BroadcastResult {
    override val isAccepted: Boolean = false
  }

  private val maxReasonChars = 240
  private val longHex = "(?i)[0-9a-f]{16,}".r
  private val minRelayTag = "min relay fee not met"
  private val minRelayClause =
    """(?is)min\s+relay\s+fee\s+not\s+met\s*[,;:]?\s*(?:paid\s+)?(?<![-0-9.])([0-9]{1,18})(?![0-9.])\s*<\s*(?<![-0-9.])([0-9]{1,18})(?![0-9.])(?:\s+required)?""".r
  private val knownValidationCodes = Set(-25, -26, -27)

  private def bounded(reason: String): String = reason.take(maxReasonChars)

  private def redact(reason: String): String = {
    longHex.replaceAllIn(reason, "<hex>")
  }

  // What a server says is shown to a user, so it is made short and without anything which looks like a key or a tx
  def shownReason(error: Error): String = redact(bounded(error.message))

  private def parseRequiredTotalFeeSat(fullReason: String): Option[Long] = {
    minRelayClause.findFirstMatchIn(fullReason).flatMap { m =>
      val paidSat = BigInt(m.group(1))
      val requiredSat = BigInt(m.group(2))
      val valid = paidSat >= 0 && requiredSat >= paidSat && requiredSat <= Long.MaxValue
      if (valid) Some(requiredSat.toLong) else None
    }
  }

  private def isTimeoutText(text: String): Boolean = {
    val lower = text.toLowerCase
    lower.contains("timeout") || lower.contains("timed out")
  }

  private def isDisconnectedText(text: String): Boolean = {
    val lower = text.toLowerCase
    lower.contains("disconnected") || lower.contains("not connected")
  }

  private def hasValidationEvidence(error: Error, raw: String): Boolean = {
    val lower = raw.toLowerCase
    val knownValidationCode = knownValidationCodes.contains(error.code)
    val knownValidationText = lower.contains(minRelayTag) ||
      lower.contains("rejected by network rules") ||
      lower.contains("bad-txns-") ||
      lower.contains("txn-mempool-conflict") ||
      lower.contains("non-mandatory-script-verify-flag") ||
      lower.contains("insufficient fee") ||
      lower.contains("dust")
    knownValidationCode || knownValidationText
  }

  private def isRpcInternalOrUnexpectedCode(code: Int): Boolean = {
    code == -32603 || code == -32602 || code == -32601 || code == -32600
  }

  def fromError(error: Error): BroadcastResult = {
    val fullRaw = Option(error.message).getOrElse("")
    val raw = bounded(fullRaw)
    val redacted = redact(raw)
    val lowerFull = fullRaw.toLowerCase

    if (isTimeoutText(fullRaw)) UnknownOutcome(UnknownKind.Timeout, Some(redacted))
    else if (isDisconnectedText(fullRaw)) UnknownOutcome(UnknownKind.Disconnected, Some(redacted))
    else if (isRpcInternalOrUnexpectedCode(error.code)) UnknownOutcome(UnknownKind.Transport, Some(redacted))
    else if (hasValidationEvidence(error, fullRaw)) {
      val required = parseRequiredTotalFeeSat(fullRaw)
      val rejectionType = if (lowerFull.contains(minRelayTag)) Some("min-relay-fee") else None
      val feeUnit = required.map(_ => "sat-total")
      ExplicitRejected(rawReason = raw, redactedReason = redacted, rejectionType = rejectionType, requiredTotalFeeSat = required, requiredFeeUnit = feeUnit)
    } else {
      UnknownOutcome(UnknownKind.Transport, Some(redacted))
    }
  }

  def fromThrowable(t: Throwable): BroadcastResult = {
    val detail = Option(t.getMessage).map(m => redact(bounded(m))).filter(_.nonEmpty)
    t match {
      case _: TimeoutException => UnknownOutcome(UnknownKind.Timeout, detail)
      case _ =>
        val lower = detail.getOrElse(new String).toLowerCase
        if (lower.contains("timeout") || lower.contains("timed out")) UnknownOutcome(UnknownKind.Timeout, detail)
        else if (lower.contains("disconnected") || lower.contains("not connected")) UnknownOutcome(UnknownKind.Disconnected, detail)
        else UnknownOutcome(UnknownKind.Transport, detail)
    }
  }
}
