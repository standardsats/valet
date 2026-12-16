package finance.valet

import fr.acinq.bitcoin._
import fr.acinq.bitcoin.Crypto.PublicKey
import org.junit.Assert.{assertEquals, assertFalse, assertTrue}
import org.junit.Test
import scodec.bits.ByteVector

class OnChainRecoveryModelSpec {

  private val identity = BroadcastCandidateIdentity("electrum-a", "signet", "candidate-1")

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
  def timestampOnlyUpdateDoesNotRequireReviewOrResign: Unit = {
    val prev = snapshot(updatedAtMs = 1000L)
    val next = snapshot(updatedAtMs = 2000L)

    val change = BroadcastApprovalChange.detect(prev, next)
    assertFalse(change.requiresFreshReview)
    assertFalse(change.requiresNewSignature)
    assertTrue(change.timestampOnlyUpdate)
    assertTrue(change.changedFields.isEmpty)
  }

  @Test
  def feeChangeRequiresFreshReview: Unit = {
    val change = BroadcastApprovalChange.detect(snapshot(), snapshot(fee = 154L))
    assertTrue(change.requiresFreshReview)
    assertFalse(change.timestampOnlyUpdate)
    assertTrue(change.changedFields.contains("fee"))
  }

  @Test
  def unsignedBytesChangeRequiresReviewAndResign: Unit = {
    val change = BroadcastApprovalChange.detect(snapshot(), snapshot(unsignedTxHash = "unsigned-b"))
    assertTrue(change.requiresFreshReview)
    assertTrue(change.requiresNewSignature)
    assertTrue(change.changedFields.contains("unsigned-tx-bytes"))
  }

  @Test
  def signedBytesOnlyChangeDoesNotRequireFreshReviewOrResign: Unit = {
    val change = BroadcastApprovalChange.detect(snapshot(), snapshot(signedTxHash = "signed-b"))
    assertFalse(change.requiresFreshReview)
    assertFalse(change.requiresNewSignature)
    assertTrue(change.changedFields.contains("signed-tx-bytes"))
  }

  @Test
  def orderedOrDuplicatedOutputsAndInputSequenceChangesRequireFreshReview: Unit = {
    val reorderedOutputs = Vector("script-2" -> 4000L, "script-1" -> 6000L)
    val outputOrderChange = BroadcastApprovalChange.detect(
      snapshot(outputRows = Vector("script-1" -> 6000L, "script-2" -> 4000L)),
      snapshot(outputRows = reorderedOutputs)
    )
    assertTrue(outputOrderChange.requiresFreshReview)
    assertTrue(outputOrderChange.requiresNewSignature)
    assertTrue(outputOrderChange.changedFields.contains("outputs"))

    val duplicateOutputChange = BroadcastApprovalChange.detect(
      snapshot(outputRows = Vector("script-1" -> 5000L, "script-1" -> 5000L)),
      snapshot(outputRows = Vector("script-1" -> 10000L))
    )
    assertTrue(duplicateOutputChange.requiresFreshReview)

    val sequenceChange = BroadcastApprovalChange.detect(snapshot(), snapshot(inputSequences = Vector(0xfffffffeL)))
    assertTrue(sequenceChange.requiresFreshReview)
    assertTrue(sequenceChange.requiresNewSignature)
    assertTrue(sequenceChange.changedFields.contains("input-sequences"))
  }

  @Test
  def identityVersionAndLockTimeChangesRequireFreshReview: Unit = {
    val prev = snapshot()
    val nextIdentity = prev.copy(identity = BroadcastCandidateIdentity("electrum-b", "signet", "candidate-2"))

    val identityChange = BroadcastApprovalChange.detect(prev, nextIdentity)
    assertTrue(identityChange.requiresFreshReview)
    assertTrue(identityChange.changedFields.contains("candidate"))
    assertEquals(false, identityChange.timestampOnlyUpdate)

    val versionChange = BroadcastApprovalChange.detect(prev, snapshot(version = 3L))
    assertTrue(versionChange.requiresFreshReview)
    assertTrue(versionChange.requiresNewSignature)
    assertTrue(versionChange.changedFields.contains("version"))

    val lockTimeChange = BroadcastApprovalChange.detect(prev, snapshot(lockTime = 1L))
    assertTrue(lockTimeChange.requiresFreshReview)
    assertTrue(lockTimeChange.requiresNewSignature)
    assertTrue(lockTimeChange.changedFields.contains("locktime"))
  }

  @Test
  def unsignedIntentFingerprintIgnoresWitnessAndScriptSigButTracksIntentFields: Unit = {
    val baseTx = Transaction(
      version = 2,
      txIn = TxIn(OutPoint(ByteVector32.One, 0), ByteVector.empty, 0xfffffffdL, ScriptWitness.empty) :: Nil,
      txOut = TxOut(1500L.sat, Script.write(Script.pay2wpkh(PublicKey.fromBin(ByteVector.fromValidHex("02" + "11" * 32), checkValid = false)))) :: Nil,
      lockTime = 0
    )

    val withSigningData = baseTx
      .updateSigScript(0, ByteVector.fill(8)(0x2a.toByte))
      .updateWitness(0, ScriptWitness(ByteVector.fill(71)(0x30.toByte) :: ByteVector.fill(33)(0x03.toByte) :: Nil))

    assertEquals(UnsignedIntentFingerprint.of(baseTx), UnsignedIntentFingerprint.of(withSigningData))

    val changedOutput = baseTx.copy(txOut = TxOut(1499L.sat, baseTx.txOut.head.publicKeyScript) :: Nil)
    assertFalse(UnsignedIntentFingerprint.of(baseTx) == UnsignedIntentFingerprint.of(changedOutput))
  }
}
