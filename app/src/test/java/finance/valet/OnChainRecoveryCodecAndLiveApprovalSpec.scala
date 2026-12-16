package finance.valet

import fr.acinq.bitcoin._
import fr.acinq.bitcoin.Crypto.PublicKey
import fr.acinq.eclair.blockchain.BroadcastResult
import org.junit.Assert.assertNotEquals
import org.junit.Assert.{assertEquals, assertFalse, assertTrue}
import org.junit.Test
import scodec.bits.ByteVector

import java.util.concurrent.{CountDownLatch, TimeUnit}
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.{Future, Promise}

class OnChainRecoveryCodecAndLiveApprovalSpec {
  private val identity = BroadcastCandidateIdentity("wallet-a", "signet", "single")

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
  def codecRoundTripKeepsMultipleWalletEntries: Unit = {
    val entries = Vector(
      PendingUnknownBroadcast(BroadcastCandidateIdentity("wallet-a", "signet", "single"), "txid-a", Some("detail-a"), 111L, PendingBroadcastState.Reserved),
      PendingUnknownBroadcast(BroadcastCandidateIdentity("wallet-b", "tnet4", "batch"), "txid-b", None, 222L, PendingBroadcastState.Unknown)
    )

    val encoded = PendingUnknownBroadcastCodec.encode(entries)
    val decoded = PendingUnknownBroadcastCodec.decode(encoded)

    assertEquals(entries, decoded)
  }

  @Test
  def codecLegacyDecodeRebuildsSingleEntryAndDecodeResultDistinguishesAbsentFromMalformed: Unit = {
    val legacy = PendingUnknownBroadcastCodec.decodeLegacy(
      backend = Some("wallet-a"),
      network = Some("signet"),
      candidate = Some("single"),
      txid = Some("txid-legacy"),
      detail = Some("legacy-detail"),
      recordedAtMs = 333L,
      stateRaw = Some(PendingBroadcastState.Unknown.persisted)
    )

    assertEquals(1, legacy.size)
    assertEquals("txid-legacy", legacy.head.txid)

    PendingUnknownBroadcastCodec.decodeResult("[]") match {
      case PendingUnknownBroadcastCodec.Decoded(entries) => assertTrue(entries.isEmpty)
      case _ => throw new AssertionError("expected decoded empty array")
    }

    val malformedJson = s"""[{\"${PendingUnknownBroadcastCodec.BackendKey}\":\"wallet-a\"}]"""
    assertTrue(PendingUnknownBroadcastCodec.decodeResult(malformedJson).isInstanceOf[PendingUnknownBroadcastCodec.Malformed])
    assertTrue(PendingUnknownBroadcastCodec.decodeResult("not-json").isInstanceOf[PendingUnknownBroadcastCodec.Malformed])
  }

  @Test
  def liveApprovalControllerInvokesCorrectCallbacksAndStaleGuard: Unit = {
    var approveCalls = 0
    var editCalls = 0
    var resignCalls = 0
    var staleCalls = 0
    var liveCalls = 0

    LiveApprovalController.apply(
      action = LiveApprovalController.KeepApproval,
      onApprove = () => approveCalls += 1,
      onEdit = () => editCalls += 1,
      onResign = () => resignCalls += 1
    )

    LiveApprovalController.apply(
      action = LiveApprovalController.RequireReviewOnly,
      onApprove = () => approveCalls += 1,
      onEdit = () => editCalls += 1,
      onResign = () => resignCalls += 1
    )

    LiveApprovalController.apply(
      action = LiveApprovalController.RequireReviewAndResign,
      onApprove = () => approveCalls += 1,
      onEdit = () => editCalls += 1,
      onResign = () => resignCalls += 1
    )

    val live = LiveApprovalController.runIfCurrentGeneration(
      callbackGeneration = 7L,
      currentGeneration = 7L,
      onStale = () => staleCalls += 1,
      onLive = () => liveCalls += 1
    )

    val stale = LiveApprovalController.runIfCurrentGeneration(
      callbackGeneration = 6L,
      currentGeneration = 7L,
      onStale = () => staleCalls += 1,
      onLive = () => liveCalls += 1
    )

    assertEquals(1, approveCalls)
    assertEquals(1, editCalls)
    assertEquals(1, resignCalls)
    assertTrue(live)
    assertTrue(!stale)
    assertEquals(1, liveCalls)
    assertEquals(1, staleCalls)
  }

  @Test
  def actionForUsesReviewCandidateUpdateSemantics: Unit = {
    val coordinator = new OnChainSendRecoveryCoordinator(new InMemoryPendingUnknownStore)

    val feeChanged = LiveApprovalController.actionFor(coordinator, Some(snapshot(fee = 153L)), snapshot(fee = 200L))
    val unsignedChanged = LiveApprovalController.actionFor(coordinator, Some(snapshot(unsignedTxHash = "unsigned-a")), snapshot(unsignedTxHash = "unsigned-b"))
    val signedOnlyChanged = LiveApprovalController.actionFor(coordinator, Some(snapshot(signedTxHash = "signed-a")), snapshot(signedTxHash = "signed-b"))

    assertEquals(LiveApprovalController.RequireReviewOnly, feeChanged)
    assertEquals(LiveApprovalController.RequireReviewAndResign, unsignedChanged)
    assertEquals(LiveApprovalController.KeepApproval, signedOnlyChanged)
  }

  @Test
  def asyncDispatcherPendingPromiseReturnsImmediatelyAndSendsAtMostOnce: Unit = {
    val promise = Promise[BroadcastResult]()
    var sendCalls = 0
    var decisions = 0

    AsyncBroadcastDispatcher.start(
      reservation = OnChainSendRecoveryCoordinator.ReservationAccepted,
      sendFuture = {
        sendCalls = sendCalls + 1
        promise.future
      },
      toDecision = _ => OnChainSendRecoveryCoordinator.BroadcastAccepted,
      onBlocked = _ => throw new AssertionError("unexpected blocked"),
      onDecision = _ => decisions = decisions + 1
    )

    assertEquals(1, sendCalls)
    assertEquals(0, decisions)
  }

  @Test
  def asyncDispatcherFailedFutureAndSyncFactoryThrowEmitDecision: Unit = {
    val failedLatch = new CountDownLatch(1)
    var failedSeenUnknown = false

    AsyncBroadcastDispatcher.start(
      reservation = OnChainSendRecoveryCoordinator.ReservationAccepted,
      sendFuture = Future.failed(new RuntimeException("net down")),
      toDecision = result => {
        failedSeenUnknown = result.isInstanceOf[BroadcastResult.UnknownOutcome]
        OnChainSendRecoveryCoordinator.BroadcastStoreFailure("mapped")
      },
      onBlocked = _ => throw new AssertionError("unexpected blocked"),
      onDecision = _ => failedLatch.countDown()
    )

    assertTrue(failedLatch.await(1, TimeUnit.SECONDS))
    assertTrue(failedSeenUnknown)

    val thrownLatch = new CountDownLatch(1)
    var thrownSeenUnknown = false

    AsyncBroadcastDispatcher.start(
      reservation = OnChainSendRecoveryCoordinator.ReservationAccepted,
      sendFuture = throw new RuntimeException("sync throw before future"),
      toDecision = result => {
        thrownSeenUnknown = result.isInstanceOf[BroadcastResult.UnknownOutcome]
        OnChainSendRecoveryCoordinator.BroadcastStoreFailure("mapped")
      },
      onBlocked = _ => throw new AssertionError("unexpected blocked"),
      onDecision = _ => thrownLatch.countDown()
    )

    assertTrue(thrownLatch.await(1, TimeUnit.SECONDS))
    assertTrue(thrownSeenUnknown)
  }

  @Test
  def asyncDispatcherMappingFailureOnSentKeepsAcceptedProofAndBlockedSkipsSend: Unit = {
    val mappedLatch = new CountDownLatch(1)
    var mappedDecision: OnChainSendRecoveryCoordinator.BroadcastDecision = OnChainSendRecoveryCoordinator.BroadcastStoreFailure("init")

    AsyncBroadcastDispatcher.start(
      reservation = OnChainSendRecoveryCoordinator.ReservationAccepted,
      sendFuture = Future.successful(BroadcastResult.Sent),
      toDecision = _ => throw new RuntimeException("store cleanup exploded"),
      onBlocked = _ => throw new AssertionError("unexpected blocked"),
      onDecision = decision => {
        mappedDecision = decision
        mappedLatch.countDown()
      }
    )

    assertTrue(mappedLatch.await(1, TimeUnit.SECONDS))
    assertTrue(mappedDecision.isInstanceOf[OnChainSendRecoveryCoordinator.BroadcastAcceptedWithWarning])

    var sendCalls = 0
    var blockedCalls = 0
    AsyncBroadcastDispatcher.start(
      reservation = OnChainSendRecoveryCoordinator.ReservationBlocked(OnChainSendRecoveryCoordinator.GateBlockedByStoreFailure("blocked")),
      sendFuture = {
        sendCalls = sendCalls + 1
        Future.successful(BroadcastResult.Sent)
      },
      toDecision = _ => OnChainSendRecoveryCoordinator.BroadcastAccepted,
      onBlocked = _ => blockedCalls = blockedCalls + 1,
      onDecision = _ => throw new AssertionError("unexpected decision")
    )

    assertEquals(0, sendCalls)
    assertEquals(1, blockedCalls)
  }

  @Test
  def productionSnapshotMutationForcesResignWhileUnchangedControlKeepsApproval: Unit = {
    val coordinator = new OnChainSendRecoveryCoordinator(new InMemoryPendingUnknownStore)
    val script = Script.write(Script.pay2wpkh(PublicKey.fromBin(ByteVector.fromValidHex("02" + "11" * 32), checkValid = false)))
    val input = TxIn(OutPoint(ByteVector32.One, 0), ByteVector.empty, 0xfffffffdL, ScriptWitness.empty)
    val actualTx = Transaction(version = 2, txIn = input :: Nil, txOut = TxOut(1500L.sat, script) :: Nil, lockTime = 0)
    val mutatedTx = actualTx.copy(txOut = TxOut(1499L.sat, script) :: Nil)

    val preview = HubActivity.productionSnapshotFor(identity, actualTx, totalFeeSat = 153L, totalAmountSat = 1500L, updatedAtMs = 1000L)
    val unchanged = HubActivity.productionSnapshotFor(identity, actualTx, totalFeeSat = 153L, totalAmountSat = 1500L, updatedAtMs = 1001L)
    val mutated = HubActivity.productionSnapshotFor(identity, mutatedTx, totalFeeSat = 153L, totalAmountSat = 1500L, updatedAtMs = 1001L)

    val keepAction = LiveApprovalController.actionFor(coordinator, Some(preview), unchanged)
    val mutatedAction = LiveApprovalController.actionFor(coordinator, Some(preview), mutated)

    assertEquals(LiveApprovalController.KeepApproval, keepAction)
    assertEquals(LiveApprovalController.RequireReviewAndResign, mutatedAction)
    assertNotEquals(preview.unsignedTxBytesHash, mutated.unsignedTxBytesHash)

    var approve = 0
    var edit = 0
    var resign = 0
    LiveApprovalController.apply(
      action = mutatedAction,
      onApprove = () => approve = approve + 1,
      onEdit = () => edit = edit + 1,
      onResign = () => resign = resign + 1
    )

    assertEquals(0, approve)
    assertEquals(0, edit)
    assertEquals(1, resign)
  }
}
