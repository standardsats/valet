package finance.valet

import fr.acinq.eclair.blockchain.BroadcastResult
import fr.acinq.eclair.blockchain.bitcoind.rpc.Error
import org.junit.Assert.{assertEquals, assertFalse, assertTrue}
import org.junit.Test

import scala.concurrent.duration._
import scala.concurrent.{Await, Future}
import scala.concurrent.ExecutionContext.Implicits.global

class OnChainSendRecoveryCoordinatorSpec {
  private val identity = BroadcastCandidateIdentity("wallet-a", "signet", "single-send")
  private val identityBatch = BroadcastCandidateIdentity("wallet-a", "signet", "batch-send")
  private val identityRenamed = BroadcastCandidateIdentity("wallet-a-renamed", "signet", "single-send")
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

  @Test
  def minRelayRejectReturnsReviewDecisionWithParsedTotalFee: Unit = {
    val store = new InMemoryPendingUnknownStore
    val coordinator = new OnChainSendRecoveryCoordinator(store, nowMs = () => 42L)
    val result = BroadcastResult.fromError(Error(26, "min relay fee not met, paid 152 < 153"))

    val decision = coordinator.handleBroadcastResult(identity, txid = "txid-a", result)
    assertTrue(decision.isInstanceOf[OnChainSendRecoveryCoordinator.BroadcastRejected])

    val rejected = decision.asInstanceOf[OnChainSendRecoveryCoordinator.BroadcastRejected]
    assertTrue(rejected.isMinRelayFee)
    assertEquals(Some(153L), rejected.requiredTotalFeeSat)
    assertEquals(Some("sat-total"), rejected.requiredFeeUnit)
  }

  @Test
  def unknownOutcomeBlocksSecondAttemptAcrossCoordinatorRecreation: Unit = {
    val store = new InMemoryPendingUnknownStore
    val coordinator1 = new OnChainSendRecoveryCoordinator(store, nowMs = () => 777L)

    val unknown = BroadcastResult.fromError(Error(-32603, "backend disconnected"))
    val decision = coordinator1.handleBroadcastResult(identity, txid = "txid-unknown", unknown)
    assertTrue(decision.isInstanceOf[OnChainSendRecoveryCoordinator.BroadcastUnknownPending])

    val coordinator2 = new OnChainSendRecoveryCoordinator(store, nowMs = () => 888L)
    val gate = coordinator2.gateNewAttempt(identity)
    assertTrue(gate.isInstanceOf[OnChainSendRecoveryCoordinator.GateBlockedByPendingUnknown])

    val pending = gate.asInstanceOf[OnChainSendRecoveryCoordinator.GateBlockedByPendingUnknown].pending
    assertEquals("txid-unknown", pending.txid)
    assertEquals(777L, pending.recordedAtMs)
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

  @Test
  def opaqueBackendErrorStillReturnsUsableUnknownPending: Unit = {
    val store = new InMemoryPendingUnknownStore
    val coordinator = new OnChainSendRecoveryCoordinator(store, nowMs = () => 909L)

    val decision = coordinator.handleBroadcastResult(identity, txid = "txid-opaque", BroadcastResult.fromError(Error(1, "opaque backend issue")))
    assertTrue(decision.isInstanceOf[OnChainSendRecoveryCoordinator.BroadcastUnknownPending])

    val pending = decision.asInstanceOf[OnChainSendRecoveryCoordinator.BroadcastUnknownPending].pending
    assertEquals("txid-opaque", pending.txid)
    assertEquals(909L, pending.recordedAtMs)
  }

  @Test
  def unknownFromSingleMustAlsoBlockBatchForSameWalletAndNetwork: Unit = {
    val store = new InMemoryPendingUnknownStore
    val coordinator = new OnChainSendRecoveryCoordinator(store, nowMs = () => 1001L)

    coordinator.handleBroadcastResult(identity, txid = "txid-a", BroadcastResult.fromError(Error(-32603, "backend disconnected")))
    val gate = coordinator.gateNewAttempt(identityBatch)

    assertTrue(gate.isInstanceOf[OnChainSendRecoveryCoordinator.GateBlockedByPendingUnknown])
  }

  @Test
  def unknownFromWalletAThenWalletBMustNotEraseWalletAState: Unit = {
    val store = new InMemoryPendingUnknownStore
    val coordinator = new OnChainSendRecoveryCoordinator(store, nowMs = () => 2002L)

    coordinator.handleBroadcastResult(identity, txid = "txid-a", BroadcastResult.fromError(Error(-32603, "backend disconnected")))
    coordinator.handleBroadcastResult(identityWalletB, txid = "txid-b", BroadcastResult.fromError(Error(-32603, "backend disconnected")))

    val gateA = coordinator.gateNewAttempt(identity)
    assertTrue(gateA.isInstanceOf[OnChainSendRecoveryCoordinator.GateBlockedByPendingUnknown])
  }

  @Test
  def unrelatedSentMustNotClearPendingUnknownForAnotherWallet: Unit = {
    val store = new InMemoryPendingUnknownStore
    val coordinator = new OnChainSendRecoveryCoordinator(store, nowMs = () => 3003L)

    coordinator.handleBroadcastResult(identity, txid = "txid-a", BroadcastResult.fromError(Error(-32603, "backend disconnected")))
    coordinator.handleBroadcastResult(identityWalletB, txid = "txid-b", BroadcastResult.Sent)

    val gateA = coordinator.gateNewAttempt(identity)
    assertTrue(gateA.isInstanceOf[OnChainSendRecoveryCoordinator.GateBlockedByPendingUnknown])
  }

  @Test
  def reserveBoundaryPersistsAndBlocksBeforeBroadcast: Unit = {
    val store = new InMemoryPendingUnknownStore
    val coordinator = new OnChainSendRecoveryCoordinator(store, nowMs = () => 4004L)

    val reserve = coordinator.reserveBroadcastBoundary(identity, txid = "txid-reserved")
    assertEquals(OnChainSendRecoveryCoordinator.ReservationAccepted, reserve)

    val gate = coordinator.gateNewAttempt(identityBatch)
    assertTrue(gate.isInstanceOf[OnChainSendRecoveryCoordinator.GateBlockedByPendingUnknown])
    val pending = gate.asInstanceOf[OnChainSendRecoveryCoordinator.GateBlockedByPendingUnknown].pending
    assertEquals(PendingBroadcastState.Reserved, pending.state)
    assertEquals(4004L, pending.recordedAtMs)
  }

  @Test
  def sentWithStoreFailureStillReturnsAcceptedWithWarning: Unit = {
    val failingStore = new PendingUnknownStore {
      private var state: Vector[PendingUnknownBroadcast] = Vector.empty
      override def loadAll: Either[String, Vector[PendingUnknownBroadcast]] = Right(state)
      override def saveAll(entries: Vector[PendingUnknownBroadcast]): Boolean = {
        if (entries.isEmpty) false else {
          state = entries
          true
        }
      }
    }

    val coordinator = new OnChainSendRecoveryCoordinator(failingStore, nowMs = () => 5050L)
    assertEquals(OnChainSendRecoveryCoordinator.ReservationAccepted, coordinator.reserveBroadcastBoundary(identity, "txid-sent"))

    val decision = coordinator.handleBroadcastResult(identity, txid = "txid-sent", BroadcastResult.Sent)
    assertTrue(decision.isInstanceOf[OnChainSendRecoveryCoordinator.BroadcastAcceptedWithWarning])
    val warning = decision.asInstanceOf[OnChainSendRecoveryCoordinator.BroadcastAcceptedWithWarning]
    assertTrue(warning.reason.contains("failed to persist sent state"))

    // The Reserved entry could not be cleared, so it still blocks the next attempt and can be cleared from its dialog
    val gate = coordinator.gateNewAttempt(identity)
    assertTrue(gate.isInstanceOf[OnChainSendRecoveryCoordinator.GateBlockedByPendingUnknown])
    val pending = gate.asInstanceOf[OnChainSendRecoveryCoordinator.GateBlockedByPendingUnknown].pending
    assertEquals("txid-sent", pending.txid)
    assertEquals(PendingBroadcastState.Reserved, pending.state)
  }

  @Test
  def passingStoreFailuresDoNotBlockLaterAttempts: Unit = {
    val flakyStore = new PendingUnknownStore {
      var loadFails = false
      var saveFails = false
      private var state: Vector[PendingUnknownBroadcast] = Vector.empty
      override def loadAll: Either[String, Vector[PendingUnknownBroadcast]] = if (loadFails) Left("io error") else Right(state)
      override def saveAll(entries: Vector[PendingUnknownBroadcast]): Boolean = !saveFails && { state = entries; true }
    }

    val coordinator = new OnChainSendRecoveryCoordinator(flakyStore)

    flakyStore.saveFails = true
    val reserve = coordinator.reserveBroadcastBoundary(identity, txid = "txid-flaky")
    assertTrue(reserve.isInstanceOf[OnChainSendRecoveryCoordinator.ReservationBlocked])
    flakyStore.saveFails = false
    assertEquals(OnChainSendRecoveryCoordinator.GateAllowed, coordinator.gateNewAttempt(identity))

    flakyStore.loadFails = true
    assertTrue(coordinator.gateNewAttempt(identity).isInstanceOf[OnChainSendRecoveryCoordinator.GateBlockedByStoreFailure])
    flakyStore.loadFails = false
    assertEquals(OnChainSendRecoveryCoordinator.GateAllowed, coordinator.gateNewAttempt(identity))
    assertEquals(OnChainSendRecoveryCoordinator.ReservationAccepted, coordinator.reserveBroadcastBoundary(identity, txid = "txid-flaky"))
  }

  @Test
  def reservationStoreFailureBlocksBeforeBackendCallBoundary: Unit = {
    val alwaysFailStore = new PendingUnknownStore {
      override def loadAll: Either[String, Vector[PendingUnknownBroadcast]] = Right(Vector.empty)
      override def saveAll(entries: Vector[PendingUnknownBroadcast]): Boolean = false
    }

    val coordinator = new OnChainSendRecoveryCoordinator(alwaysFailStore)
    val reserve = coordinator.reserveBroadcastBoundary(identity, txid = "txid-no-broadcast")
    assertTrue(reserve.isInstanceOf[OnChainSendRecoveryCoordinator.ReservationBlocked])

    val blocked = reserve.asInstanceOf[OnChainSendRecoveryCoordinator.ReservationBlocked].gate
    assertTrue(blocked.isInstanceOf[OnChainSendRecoveryCoordinator.GateBlockedByStoreFailure])
  }

  @Test
  def reservationIsNotProofReserveAgainBlockedUntilDefiniteResult: Unit = {
    val store = new InMemoryPendingUnknownStore
    val coordinator = new OnChainSendRecoveryCoordinator(store, nowMs = () => 6060L)

    assertEquals(OnChainSendRecoveryCoordinator.ReservationAccepted, coordinator.reserveBroadcastBoundary(identity, txid = "txid-shared"))

    val sameTxidReserve = coordinator.reserveBroadcastBoundary(identityBatch, txid = "txid-shared")
    assertTrue(sameTxidReserve.isInstanceOf[OnChainSendRecoveryCoordinator.ReservationBlocked])

    val differentTxidReserve = coordinator.reserveBroadcastBoundary(identityBatch, txid = "txid-new")
    assertTrue(differentTxidReserve.isInstanceOf[OnChainSendRecoveryCoordinator.ReservationBlocked])

    val sent = coordinator.handleBroadcastResult(identityBatch, txid = "txid-shared", BroadcastResult.Sent)
    assertTrue(sent == OnChainSendRecoveryCoordinator.BroadcastAccepted || sent.isInstanceOf[OnChainSendRecoveryCoordinator.BroadcastAcceptedWithWarning])
    assertEquals(OnChainSendRecoveryCoordinator.ReservationAccepted, coordinator.reserveBroadcastBoundary(identityBatch, txid = "txid-shared"))
  }

  @Test
  def sharedStoreCrossInstanceReservesDoNotLoseEntries: Unit = {
    val sharedStore = new PendingUnknownStore {
      @volatile private var state: Vector[PendingUnknownBroadcast] = Vector.empty

      override val coordinationKey: String = "shared-store-lock-test"

      override def loadAll: Either[String, Vector[PendingUnknownBroadcast]] = {
        val snapshot = state
        Thread.sleep(120)
        Right(snapshot)
      }

      override def saveAll(entries: Vector[PendingUnknownBroadcast]): Boolean = {
        state = entries
        true
      }
    }

    val coordinatorA = new OnChainSendRecoveryCoordinator(sharedStore, nowMs = () => 1111L)
    val coordinatorB = new OnChainSendRecoveryCoordinator(sharedStore, nowMs = () => 2222L)

    val reserveA = Future(coordinatorA.reserveBroadcastBoundary(identity, txid = "txid-a"))
    val reserveB = Future(coordinatorB.reserveBroadcastBoundary(identityWalletB, txid = "txid-b"))

    assertEquals(OnChainSendRecoveryCoordinator.ReservationAccepted, Await.result(reserveA, 3.seconds))
    assertEquals(OnChainSendRecoveryCoordinator.ReservationAccepted, Await.result(reserveB, 3.seconds))

    val entries = sharedStore.loadAll.right.get
    assertEquals(2, entries.size)
    assertTrue(entries.exists(_.txid == "txid-a"))
    assertTrue(entries.exists(_.txid == "txid-b"))
  }

  @Test
  def sentCallbackFromDifferentCandidateClearsMatchingPendingUnknown: Unit = {
    val store = new InMemoryPendingUnknownStore
    val coordinator = new OnChainSendRecoveryCoordinator(store, nowMs = () => 7070L)

    assertEquals(OnChainSendRecoveryCoordinator.ReservationAccepted, coordinator.reserveBroadcastBoundary(identity, txid = "txid-shared-clear"))

    val staleSent = coordinator.handleBroadcastResult(identityBatch, txid = "txid-shared-clear", BroadcastResult.Sent)
    assertTrue(staleSent.isInstanceOf[OnChainSendRecoveryCoordinator.BroadcastAcceptedWithWarning] || staleSent == OnChainSendRecoveryCoordinator.BroadcastAccepted)

    val gate = coordinator.gateNewAttempt(identity)
    assertEquals(OnChainSendRecoveryCoordinator.GateAllowed, gate)
  }

  @Test
  def malformedPersistentStateBlocksGateAndReserveFailClosed: Unit = {
    val malformedStore = new PendingUnknownStore {
      override def loadAll: Either[String, Vector[PendingUnknownBroadcast]] = Left("json parse error")
      override def saveAll(entries: Vector[PendingUnknownBroadcast]): Boolean = true
    }
    val coordinator = new OnChainSendRecoveryCoordinator(malformedStore)

    val gate = coordinator.gateNewAttempt(identity)
    assertTrue(gate.isInstanceOf[OnChainSendRecoveryCoordinator.GateBlockedByStoreFailure])

    val reserve = coordinator.reserveBroadcastBoundary(identity, "txid-new")
    assertTrue(reserve.isInstanceOf[OnChainSendRecoveryCoordinator.ReservationBlocked])
    val blocked = reserve.asInstanceOf[OnChainSendRecoveryCoordinator.ReservationBlocked].gate
    assertTrue(blocked.isInstanceOf[OnChainSendRecoveryCoordinator.GateBlockedByStoreFailure])
  }

  @Test
  def explicitRejectClearsOnlyMatchingReservationAndEnablesFreshCandidate: Unit = {
    val store = new InMemoryPendingUnknownStore
    val coordinator = new OnChainSendRecoveryCoordinator(store, nowMs = () => 8080L)

    assertEquals(OnChainSendRecoveryCoordinator.ReservationAccepted, coordinator.reserveBroadcastBoundary(identity, "txid-rejected"))
    val rejected = coordinator.handleBroadcastResult(identity, "txid-rejected", BroadcastResult.fromError(Error(26, "min relay fee not met, paid 152 < 153")))
    assertTrue(rejected.isInstanceOf[OnChainSendRecoveryCoordinator.BroadcastRejected])

    assertEquals(OnChainSendRecoveryCoordinator.GateAllowed, coordinator.gateNewAttempt(identity))
    assertEquals(OnChainSendRecoveryCoordinator.ReservationAccepted, coordinator.reserveBroadcastBoundary(identity, "txid-reviewed"))

    val sent = coordinator.handleBroadcastResult(identityBatch, "txid-reviewed", BroadcastResult.Sent)
    assertTrue(sent == OnChainSendRecoveryCoordinator.BroadcastAccepted || sent.isInstanceOf[OnChainSendRecoveryCoordinator.BroadcastAcceptedWithWarning])
    assertEquals(OnChainSendRecoveryCoordinator.GateAllowed, coordinator.gateNewAttempt(identity))
  }
}
