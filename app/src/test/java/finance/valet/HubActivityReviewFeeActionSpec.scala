package finance.valet

import fr.acinq.bitcoin._
import fr.acinq.bitcoin.Crypto.PublicKey
import org.junit.Assert.{assertFalse, assertTrue}
import org.junit.Test
import scodec.bits.ByteVector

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
}
