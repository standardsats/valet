package finance.valet

import fr.acinq.bitcoin._
import fr.acinq.bitcoin.Crypto.PublicKey
import fr.acinq.eclair.blockchain.BroadcastResult
import fr.acinq.eclair.blockchain.bitcoind.rpc.Error
import fr.acinq.eclair.blockchain.electrum.ElectrumWallet
import fr.acinq.eclair.blockchain.fee.FeeratePerKw
import immortan.{OpReturnTxDescription, PlainTxDescription, RBFParams, TxDescription}
import immortan.utils.ImplicitJsonFormats._
import org.junit.Assert.{assertEquals, assertFalse, assertTrue}
import org.junit.Test
import scodec.bits.ByteVector
import spray.json._

import scala.concurrent.duration._
import scala.concurrent.{Await, Future}
import scala.util.Try
class HubActivityReviewFeeActionSpec {
  private val script = Script.write(Script.pay2wpkh(PublicKey.fromBin(ByteVector.fromValidHex("02" + "11" * 32), checkValid = false)))
  private val input = TxIn(OutPoint(ByteVector32.One, 0), ByteVector.empty, 0xfffffffdL, ScriptWitness.empty)
  private val tx = Transaction(version = 2, txIn = input :: Nil, txOut = TxOut(1500L.sat, script) :: Nil, lockTime = 0)

  @Test
  def minRelayRejectionUsesReviewFeeEditOnlyFlowPreservingIntent: Unit = {
    val rejected = OnChainSendRecoveryCoordinator.BroadcastRejected(
      rawReason = "min relay fee not met, 152 < 153",
      requiredTotalFeeSat = Some(153L),
      requiredFeeUnit = Some("sat-total"),
      isMinRelayFee = true
    )

    val action = HubActivity.reviewFeeActionFor(rejected)

    assertTrue(action.openDraftEdit)
    assertTrue(action.preserveIntent)
    assertFalse(action.shouldSign)
    assertFalse(action.shouldBroadcast)
  }

  @Test
  def staleGenerationBlocksFinalSendApproval: Unit = {
    val approved = Some(7L -> UnsignedIntentFingerprint.of(tx))
    assertFalse(HubActivity.isApprovedFinalSend(
      callbackGeneration = 7L,
      currentGeneration = 8L,
      approvedGenerationAndFingerprint = approved,
      tx = tx
    ))
  }

  @Test
  def oldSignCallbackFingerprintCannotApproveDifferentCandidate: Unit = {
    val approved = Some(9L -> UnsignedIntentFingerprint.of(tx))
    val mutatedTx = tx.copy(txOut = TxOut(1499L.sat, script) :: Nil)

    assertFalse(HubActivity.isApprovedFinalSend(
      callbackGeneration = 9L,
      currentGeneration = 9L,
      approvedGenerationAndFingerprint = approved,
      tx = mutatedTx
    ))
  }

  @Test
  def generationLeftDiagnosticContainsFlowRateAndCodeOnly: Unit = {
    val diag = HubActivity.rbfGenerationDiagnostic(
      flow = "boost",
      previousTxid = tx.txid,
      requestedRate = FeeratePerKw(250.sat),
      result = Left(ElectrumWallet.PARENTS_MISSING)
    )

    assertTrue(diag.contains("flow=boost"))
    assertTrue(diag.contains("requested_sat_vb=1"))
    assertTrue(diag.contains("stage=generation-left"))
    assertTrue(diag.contains("code=parents-missing"))
  }

  @Test
  def generationDiagnosticFlagsUnchangedGeneratedTxidSafely: Unit = {
    val generated = ElectrumWallet.SendAllResponse(
      pubKeyScriptToAmount = Map.empty,
      data = null,
      tx = tx,
      fee = 120L.sat
    )

    val diag = HubActivity.rbfGenerationDiagnostic(
      flow = "boost",
      previousTxid = tx.txid,
      requestedRate = FeeratePerKw(250.sat),
      result = Right(generated)
    )

    assertTrue(diag.contains("stage=generated"))
    assertTrue(diag.contains("same_txid=true"))
  }

  @Test
  def generationExceptionDiagnosticContainsErrorClassNotMessage: Unit = {
    val diag = HubActivity.rbfGenerationExceptionDiagnostic(
      flow = "cancel",
      previousTxid = tx.txid,
      requestedRate = FeeratePerKw(500.sat),
      error = new IllegalStateException("contains user text")
    )

    assertTrue(diag.contains("stage=generation-exception"))
    assertTrue(diag.contains("error_class=IllegalStateException"))
    assertFalse(diag.contains("contains user text"))
  }

  @Test
  def stageExceptionDiagnosticAttributesPrecheckBroadcastAndStorage: Unit = {
    val precheck = HubActivity.rbfStageExceptionDiagnostic(
      flow = "boost",
      stage = "precheck",
      previousTxid = tx.txid,
      requestedRate = FeeratePerKw(250.sat),
      error = new IllegalArgumentException("sensitive text")
    )
    assertTrue(precheck.contains("stage=precheck-exception"))
    assertFalse(precheck.contains("sensitive text"))

    val broadcast = HubActivity.rbfStageExceptionDiagnostic(
      flow = "boost",
      stage = "broadcast",
      previousTxid = tx.txid,
      requestedRate = FeeratePerKw(500.sat),
      error = new RuntimeException("backend detail")
    )
    assertTrue(broadcast.contains("stage=broadcast-exception"))
    assertTrue(broadcast.contains("error_class=RuntimeException"))
    assertFalse(broadcast.contains("backend detail"))

    val storage = HubActivity.rbfStageExceptionDiagnostic(
      flow = "cancel",
      stage = "storage",
      previousTxid = tx.txid,
      requestedRate = FeeratePerKw(1000.sat),
      error = new IllegalStateException("db detail")
    )
    assertTrue(storage.contains("stage=storage-exception"))
    assertTrue(storage.contains("flow=cancel"))
    assertFalse(storage.contains("db detail"))
  }

  @Test
  def precheckFailureLogsOnlyPrecheckAndSkipsGeneration: Unit = {
    val stages = scala.collection.mutable.ArrayBuffer.empty[String]
    @volatile var generationCalled = false

    val routed = HubActivity.rbfRouteAfterPrecheck(
      checked = Future.failed[Int](new IllegalStateException("precheck-failed")),
      generation = {
        generationCalled = true
        Future.successful(42)
      },
      onPrecheckError = _ => stages += "precheck",
      onGenerationError = _ => stages += "generation"
    )

    assertTrue(Try(Await.result(routed, 1.second)).isFailure)
    assertFalse(generationCalled)
    assertEquals(List("precheck"), stages.toList)
  }

  @Test
  def broadcastDiagnosticsCoverAcceptedRejectedAndUnknownWithoutRawReason: Unit = {
    val accepted = HubActivity.rbfBroadcastDiagnostic(
      flow = "boost",
      previousTxid = tx.txid,
      candidateTxid = tx.txid,
      requestedRate = FeeratePerKw(250.sat),
      result = BroadcastResult.Sent
    )
    assertTrue(accepted.contains("outcome=accepted"))
    assertTrue(accepted.contains("same_txid=true"))

    val rejected = HubActivity.rbfBroadcastDiagnostic(
      flow = "boost",
      previousTxid = tx.txid,
      candidateTxid = ByteVector32.One,
      requestedRate = FeeratePerKw(500.sat),
      result = BroadcastResult.fromError(Error(26, "min relay fee not met, paid 152 < 153"))
    )
    assertTrue(rejected.contains("outcome=rejected"))
    assertTrue(rejected.contains("rejection_type=min-relay-fee"))
    assertTrue(rejected.contains("required_total_fee_sat=153"))

    val unknown = HubActivity.rbfBroadcastDiagnostic(
      flow = "cancel",
      previousTxid = tx.txid,
      candidateTxid = ByteVector32.Zeroes,
      requestedRate = FeeratePerKw(1000.sat),
      result = BroadcastResult.fromError(Error(-32603, "temporary backend issue"))
    )
    assertTrue(unknown.contains("outcome=unknown"))
    assertTrue(unknown.contains("kind=Transport"))
    assertFalse(unknown.contains("temporary backend issue"))
  }

  @Test
  def hideFilterKeepsRbfRowsVisibleButStillHidesGenuineZeroOutputRows: Unit = {
    val plainEmptyNoRbf = PlainTxDescription(addresses = Nil)
    val plainEmptyBoost = PlainTxDescription(addresses = Nil, rbf = Some(RBFParams(tx.txid, TxDescription.RBF_BOOST)))
    val plainEmptyCancel = PlainTxDescription(addresses = Nil, rbf = Some(RBFParams(tx.txid, TxDescription.RBF_CANCEL)))
    val plainWithAddress = PlainTxDescription(addresses = List("bc1qexample"))

    assertTrue(HubActivity.shouldHideTxDescription(true, plainEmptyNoRbf))
    assertFalse(HubActivity.shouldHideTxDescription(true, plainEmptyBoost))
    assertFalse(HubActivity.shouldHideTxDescription(true, plainEmptyCancel))
    assertFalse(HubActivity.shouldHideTxDescription(true, plainWithAddress))
  }

  @Test
  def hideFilterOffShowsAllAndNonPlainDescriptionsRemainUnchanged: Unit = {
    val plainEmptyNoRbf = PlainTxDescription(addresses = Nil)
    val nonPlain = OpReturnTxDescription(preimages = Nil)

    assertFalse(HubActivity.shouldHideTxDescription(false, plainEmptyNoRbf))
    assertFalse(HubActivity.shouldHideTxDescription(false, nonPlain))
    assertFalse(HubActivity.shouldHideTxDescription(true, nonPlain))
  }

  @Test
  def persistedRbfJsonRoundtripKeepsBoostAndCancelVisibleUnderFilter: Unit = {
    val boostOriginal: TxDescription = PlainTxDescription(addresses = Nil, rbf = Some(RBFParams(tx.txid, TxDescription.RBF_BOOST)))
    val cancelOriginal: TxDescription = PlainTxDescription(addresses = Nil, rbf = Some(RBFParams(tx.txid, TxDescription.RBF_CANCEL)))

    val boostRoundtrip = boostOriginal.toJson.convertTo[TxDescription].asInstanceOf[PlainTxDescription]
    val cancelRoundtrip = cancelOriginal.toJson.convertTo[TxDescription].asInstanceOf[PlainTxDescription]

    assertEquals(Some(TxDescription.RBF_BOOST), boostRoundtrip.rbf.map(_.mode))
    assertEquals(Some(TxDescription.RBF_CANCEL), cancelRoundtrip.rbf.map(_.mode))
    assertTrue(boostRoundtrip.addresses.isEmpty)
    assertTrue(cancelRoundtrip.addresses.isEmpty)
    assertFalse(HubActivity.shouldHideTxDescription(true, boostRoundtrip))
    assertFalse(HubActivity.shouldHideTxDescription(true, cancelRoundtrip))
  }
}
