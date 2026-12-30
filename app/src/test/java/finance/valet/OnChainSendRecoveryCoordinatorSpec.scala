package finance.valet

import fr.acinq.eclair.blockchain.BroadcastResult
import fr.acinq.eclair.blockchain.bitcoind.rpc.Error
import org.junit.Assert.{assertEquals, assertFalse, assertTrue}
import org.junit.Test

class OnChainSendRecoveryCoordinatorSpec {
  private val identity = BroadcastCandidateIdentity("wallet-a", "signet", "single-send")
  private val identityBatch = BroadcastCandidateIdentity("wallet-a", "signet", "batch-send")
  private val identityWalletB = BroadcastCandidateIdentity("wallet-b", "signet", "single-send")

  private def snapshot(updatedAtMs: Long = 1000L,
                       unsignedTxHash: String = "unsigned-a",
                       signedTxHash: String = "signed-a",
                       fee: Long = 153L,
                       amount: Long = 10000L,
                       inputIds: Vector[String] = Vector("txid:0"),
                       outputRows: Vector[(String, Long)] = Vector("script-1" -> 10000L),
                       version: Long = 2L,
                       lockTime: Long = 0L,
                       inputSequences: Vector[Long] = Vector(0xffffffffL)): BroadcastCandidateSnapshot =
    BroadcastCandidateSnapshot(identity, unsignedTxHash, signedTxHash, fee, amount, inputIds, outputRows, version, lockTime, inputSequences, updatedAtMs)

  // What an older version has stored when it did not know if a tx was sent
  private def storeWith(entries: PendingUnknownBroadcast*): InMemoryPendingUnknownStore = {
    val store = new InMemoryPendingUnknownStore
    store.saveAll(entries.toVector)
    store
  }

  private def isBlocked(coordinator: OnChainSendRecoveryCoordinator, identity: BroadcastCandidateIdentity): Boolean =
    coordinator.gateNewAttempt(identity).isInstanceOf[OnChainSendRecoveryCoordinator.GateBlockedByPendingUnknown]

  @Test
  def minRelayRejectReturnsReviewDecisionWithParsedTotalFee: Unit = {
    val coordinator = new OnChainSendRecoveryCoordinator(new InMemoryPendingUnknownStore)
    val result = BroadcastResult.fromError(Error(26, "min relay fee not met, paid 152 < 153"))

    val decision = coordinator.handleBroadcastResult(txid = "txid-a", result)
    assertTrue(decision.isInstanceOf[OnChainSendRecoveryCoordinator.BroadcastRejected])

    val rejected = decision.asInstanceOf[OnChainSendRecoveryCoordinator.BroadcastRejected]
    assertTrue(rejected.isMinRelayFee)
    assertEquals(Some(153L), rejected.requiredTotalFeeSat)
    assertEquals(Some("sat-total"), rejected.requiredFeeUnit)
  }

  // A wallet stores a tx and reserves its coins, so there is no reason to block a next payment
  @Test
  def noResultBlocksNextPayment: Unit = {
    val store = new InMemoryPendingUnknownStore
    val coordinator = new OnChainSendRecoveryCoordinator(store)
    val unknown = BroadcastResult.fromError(Error(-32603, "backend disconnected"))
    val rejected = BroadcastResult.fromError(Error(26, "min relay fee not met, paid 152 < 153"))

    assertEquals(OnChainSendRecoveryCoordinator.BroadcastUnknown("txid-a"), coordinator.handleBroadcastResult("txid-a", unknown))
    assertEquals(OnChainSendRecoveryCoordinator.BroadcastNotSent, coordinator.handleBroadcastResult("txid-b", BroadcastResult.NotSent))
    assertEquals(OnChainSendRecoveryCoordinator.BroadcastAccepted, coordinator.handleBroadcastResult("txid-c", BroadcastResult.Sent))
    coordinator.handleBroadcastResult("txid-d", rejected)

    assertEquals(Right(Vector.empty), store.loadAll)
    for (candidate <- Seq(identity, identityBatch)) assertEquals(OnChainSendRecoveryCoordinator.GateAllowed, coordinator.gateNewAttempt(candidate))
  }

  @Test
  def entryOfOlderVersionBlocksItsWalletUntilItIsCleared: Unit = {
    val pending = PendingUnknownBroadcast(identity, "txid-a", detail = None, recordedAtMs = 777L)
    val pendingWalletB = PendingUnknownBroadcast(identityWalletB, "txid-b", detail = None, recordedAtMs = 888L, PendingBroadcastState.Reserved)
    val coordinator = new OnChainSendRecoveryCoordinator(storeWith(pending, pendingWalletB))

    // Both a single payment and a batch
    assertEquals(OnChainSendRecoveryCoordinator.GateBlockedByPendingUnknown(pending), coordinator.gateNewAttempt(identity))
    assertEquals(OnChainSendRecoveryCoordinator.GateBlockedByPendingUnknown(pending), coordinator.gateNewAttempt(identityBatch))
    assertEquals(OnChainSendRecoveryCoordinator.GateBlockedByPendingUnknown(pendingWalletB), coordinator.gateNewAttempt(identityWalletB))

    assertTrue(coordinator.clearPendingUnknown(identity))
    assertEquals(OnChainSendRecoveryCoordinator.GateAllowed, coordinator.gateNewAttempt(identityBatch))
    assertTrue(isBlocked(coordinator, identityWalletB))
  }

  @Test
  def storeFailureBlocksWhileItLasts: Unit = {
    val flakyStore = new PendingUnknownStore {
      var loadFails = true
      override def loadAll: Either[String, Vector[PendingUnknownBroadcast]] = if (loadFails) Left("json parse error") else Right(Vector.empty)
      override def saveAll(entries: Vector[PendingUnknownBroadcast]): Boolean = true
    }

    val coordinator = new OnChainSendRecoveryCoordinator(flakyStore)
    assertTrue(coordinator.gateNewAttempt(identity).isInstanceOf[OnChainSendRecoveryCoordinator.GateBlockedByStoreFailure])
    assertFalse(coordinator.clearPendingUnknown(identity))
    flakyStore.loadFails = false
    assertEquals(OnChainSendRecoveryCoordinator.GateAllowed, coordinator.gateNewAttempt(identity))
  }

  @Test
  def feeEditRequiresFreshReviewButNoResignWhenUnsignedBytesUnchanged: Unit = {
    val store = new InMemoryPendingUnknownStore
    val coordinator = new OnChainSendRecoveryCoordinator(store)

    val decision = coordinator.reviewCandidateUpdate(snapshot(fee = 153L), snapshot(fee = 200L))
    assertTrue(decision.isInstanceOf[OnChainSendRecoveryCoordinator.ReviewRequired])

    val review = decision.asInstanceOf[OnChainSendRecoveryCoordinator.ReviewRequired]
    assertFalse(review.requiresNewSignature)
    assertTrue(review.changedFields.contains("fee"))
  }

  @Test
  def timestampOnlyUpdateDoesNotRequireReviewOrResign: Unit = {
    val store = new InMemoryPendingUnknownStore
    val coordinator = new OnChainSendRecoveryCoordinator(store)

    val decision = coordinator.reviewCandidateUpdate(snapshot(updatedAtMs = 1000L), snapshot(updatedAtMs = 2000L))
    assertEquals(OnChainSendRecoveryCoordinator.ReviewNotRequired, decision)
  }
}
