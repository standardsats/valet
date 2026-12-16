package fr.acinq.eclair.blockchain

import fr.acinq.eclair.blockchain.bitcoind.rpc.Error
import org.junit.Assert.{assertEquals, assertFalse, assertTrue}
import org.junit.Test

class BroadcastResultSpec {

  @Test
  def minRelayFeeRejectParsesRequiredTotalFeeAndRedactsHex: Unit = {
    val error = Error(26, "min relay fee not met, 152 < 153, tx=0123456789abcdef0123456789abcdef")
    val outcome = BroadcastResult.fromError(error)

    assertTrue(outcome.isInstanceOf[BroadcastResult.ExplicitRejected])
    val rejected = outcome.asInstanceOf[BroadcastResult.ExplicitRejected]

    assertEquals(Some("min-relay-fee"), rejected.rejectionType)
    assertEquals(Some(153L), rejected.requiredTotalFeeSat)
    assertEquals(Some("sat-total"), rejected.requiredFeeUnit)
    assertTrue(rejected.redactedReason.contains("<hex>"))
    assertFalse(rejected.redactedReason.contains("0123456789abcdef"))
  }

  @Test
  def minRelayFeeParsingSupportsMultilineMessage: Unit = {
    val msg =
      """transaction rejected by backend
        |min relay fee not met:
        |  paid 152 < 153 required
        |details follow""".stripMargin

    val outcome = BroadcastResult.fromError(Error(26, msg))
    assertTrue(outcome.isInstanceOf[BroadcastResult.ExplicitRejected])
    val rejected = outcome.asInstanceOf[BroadcastResult.ExplicitRejected]
    assertEquals(Some(153L), rejected.requiredTotalFeeSat)
  }

  @Test
  def minRelayFeeParsingRejectsDecimalNegativeAndOverflowCandidates: Unit = {
    val decimal = BroadcastResult.fromError(Error(26, "min relay fee not met 152 < 153.9"))
    assertTrue(decimal.isInstanceOf[BroadcastResult.ExplicitRejected])
    assertEquals(None, decimal.asInstanceOf[BroadcastResult.ExplicitRejected].requiredTotalFeeSat)

    val negative = BroadcastResult.fromError(Error(26, "min relay fee not met -152 < 153"))
    assertTrue(negative.isInstanceOf[BroadcastResult.ExplicitRejected])
    assertEquals(None, negative.asInstanceOf[BroadcastResult.ExplicitRejected].requiredTotalFeeSat)

    val overflow = BroadcastResult.fromError(Error(26, "min relay fee not met 152 < 12345678901234567890"))
    assertTrue(overflow.isInstanceOf[BroadcastResult.ExplicitRejected])
    assertEquals(None, overflow.asInstanceOf[BroadcastResult.ExplicitRejected].requiredTotalFeeSat)
  }

  @Test
  def notConnectedErrorIsUnknownDisconnectedNotExplicitReject: Unit = {
    val outcome = BroadcastResult.fromError(Error(-1, "wallet is not connected"))
    assertTrue(outcome.isInstanceOf[BroadcastResult.UnknownOutcome])
    val unknown = outcome.asInstanceOf[BroadcastResult.UnknownOutcome]
    assertEquals(BroadcastResult.UnknownKind.Disconnected, unknown.kind)
    assertTrue(outcome.mustNotAutoRetry)
  }

  @Test
  def rpcInternalErrorIsUnknownOutcome: Unit = {
    val outcome = BroadcastResult.fromError(Error(-32603, "internal error while broadcasting"))
    assertTrue(outcome.isInstanceOf[BroadcastResult.UnknownOutcome])
    assertTrue(outcome.mustNotAutoRetry)
  }

  @Test
  def knownValidationMessageWithGenericCodeIsExplicitRejected: Unit = {
    val outcome = BroadcastResult.fromError(Error(1, "min relay fee not met, paid 152 < 153"))
    assertTrue(outcome.isInstanceOf[BroadcastResult.ExplicitRejected])
    val rejected = outcome.asInstanceOf[BroadcastResult.ExplicitRejected]
    assertEquals(Some("min-relay-fee"), rejected.rejectionType)
    assertEquals(Some(153L), rejected.requiredTotalFeeSat)
  }

  @Test
  def timeoutThrowableIsUnknownTimeout: Unit = {
    val outcome = BroadcastResult.fromThrowable(new RuntimeException("broadcast timeout after 30 seconds"))
    assertTrue(outcome.isInstanceOf[BroadcastResult.UnknownOutcome])
    val unknown = outcome.asInstanceOf[BroadcastResult.UnknownOutcome]
    assertEquals(BroadcastResult.UnknownKind.Timeout, unknown.kind)
  }

  @Test
  def timeoutErrorMessageIsUnknownTimeout: Unit = {
    val outcome = BroadcastResult.fromError(Error(2, "request timed out after 30 seconds"))
    assertTrue(outcome.isInstanceOf[BroadcastResult.UnknownOutcome])
    val unknown = outcome.asInstanceOf[BroadcastResult.UnknownOutcome]
    assertEquals(BroadcastResult.UnknownKind.Timeout, unknown.kind)
  }


  @Test
  def minRelayParserAnchorsToTaggedClauseNotEarlierComparison: Unit = {
    val msg = "unrelated 10 < 20\nmin relay fee not met, 152 < 153"
    val outcome = BroadcastResult.fromError(Error(1, msg))
    assertTrue(outcome.isInstanceOf[BroadcastResult.ExplicitRejected])
    val rejected = outcome.asInstanceOf[BroadcastResult.ExplicitRejected]
    assertEquals(Some(153L), rejected.requiredTotalFeeSat)
  }

  @Test
  def truncatedMessageMustNotParsePartialRequiredFeeDigits: Unit = {
    val filler = "x" * 194
    val required = "123456789012345678999999"
    val msg = filler + "min relay fee not met, 152 < " + required

    val outcome = BroadcastResult.fromError(Error(26, msg))
    assertTrue(outcome.isInstanceOf[BroadcastResult.ExplicitRejected])
    val rejected = outcome.asInstanceOf[BroadcastResult.ExplicitRejected]
    assertEquals(None, rejected.requiredTotalFeeSat)
  }

  @Test
  def genericPositive26WithoutKnownValidationSignalIsUnknown: Unit = {
    val outcome = BroadcastResult.fromError(Error(26, "temporary backend problem"))
    assertTrue(outcome.isInstanceOf[BroadcastResult.UnknownOutcome])
    val unknown = outcome.asInstanceOf[BroadcastResult.UnknownOutcome]
    assertEquals(BroadcastResult.UnknownKind.Transport, unknown.kind)
  }

  @Test
  def timeoutExceptionWithoutMessageIsUnknownTimeout: Unit = {
    val outcome = BroadcastResult.fromThrowable(new java.util.concurrent.TimeoutException())
    assertTrue(outcome.isInstanceOf[BroadcastResult.UnknownOutcome])
    val unknown = outcome.asInstanceOf[BroadcastResult.UnknownOutcome]
    assertEquals(BroadcastResult.UnknownKind.Timeout, unknown.kind)
  }

}