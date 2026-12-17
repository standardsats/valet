package finance.valet

import fr.acinq.bitcoin.ByteVector32
import fr.acinq.bitcoin.Crypto.PublicKey
import immortan.{ChanFundingTxDescription, PlainTxDescription, RBFParams, TxDescription}
import org.junit.Assert.{assertFalse, assertTrue}
import org.junit.Test
import scodec.bits.ByteVector

class HubActivityHideZeroOutputsSpec {
  private val zeroOutputs = PlainTxDescription(addresses = Nil)
  private val withAddress = PlainTxDescription(addresses = "bc1qexample" :: Nil)
  private val rbfBoost = PlainTxDescription(addresses = Nil, rbf = Some(RBFParams(ByteVector32.One, TxDescription.RBF_BOOST)))
  private val rbfCancel = PlainTxDescription(addresses = Nil, rbf = Some(RBFParams(ByteVector32.One, TxDescription.RBF_CANCEL)))

  @Test
  def zeroOutputTxIsHiddenOnlyWhenOptionIsEnabled: Unit = {
    assertTrue(HubActivity.shouldHideTxDescription(zeroOutputs, hideZeroOutputs = true))
    assertFalse(HubActivity.shouldHideTxDescription(zeroOutputs, hideZeroOutputs = false))
  }

  @Test
  def txWithOutputsToValetIsNeverHidden: Unit =
    assertFalse(HubActivity.shouldHideTxDescription(withAddress, hideZeroOutputs = true))

  @Test
  def rbfReplacementsAreNeverHidden: Unit = {
    assertFalse(HubActivity.shouldHideTxDescription(rbfBoost, hideZeroOutputs = true))
    assertFalse(HubActivity.shouldHideTxDescription(rbfCancel, hideZeroOutputs = true))
  }

  @Test
  def nonPlainDescriptionsAreNeverHidden: Unit = {
    val nodeId = PublicKey.fromBin(ByteVector.fromValidHex("02" + "11" * 32), checkValid = false)
    assertFalse(HubActivity.shouldHideTxDescription(ChanFundingTxDescription(nodeId), hideZeroOutputs = true))
  }
}
