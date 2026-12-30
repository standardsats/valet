package finance.valet

import fr.acinq.bitcoin._
import fr.acinq.bitcoin.Crypto.PublicKey
import fr.acinq.eclair.{addressToPublicKeyScript, publicKeyScriptToAddress}
import immortan.{ChanFundingTxDescription, PlainTxDescription, RBFParams, TxDescription}
import org.junit.Assert.{assertEquals, assertFalse, assertTrue}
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

  // An app was stopped right after a tx was stored as a sent one, so nobody knows what it was made for
  @Test
  def sentTxIsShownWithoutItsDescription: Unit = {
    val chainHash = Block.LivenetGenesisBlock.hash
    val recipient = "bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4"
    val change = publicKeyScriptToAddress(Script.write(Script.pay2wpkh(Crypto.PrivateKey(ByteVector32.One).publicKey)), chainHash).get
    def pays(addresses: String*): Transaction = Transaction(version = 2, txIn = Nil, txOut = for (address <- addresses) yield TxOut(Satoshi(1000L), addressToPublicKeyScript(address, chainHash)), lockTime = 0L)
    def described(tx: Transaction): PlainTxDescription = WalletApp.describeSentTx(Nil, tx, change :: Nil, chainHash).asInstanceOf[PlainTxDescription]

    assertEquals(recipient :: Nil, described(pays(recipient, change)).addresses)
    // Coins are sent back to the same wallet
    assertEquals(change :: Nil, described(pays(change)).addresses)
    for (tx <- pays(recipient, change) :: pays(change) :: Nil) assertFalse(HubActivity.shouldHideTxDescription(described(tx), hideZeroOutputs = true))
  }

  @Test
  def nonPlainDescriptionsAreNeverHidden: Unit = {
    val nodeId = PublicKey.fromBin(ByteVector.fromValidHex("02" + "11" * 32), checkValid = false)
    assertFalse(HubActivity.shouldHideTxDescription(ChanFundingTxDescription(nodeId), hideZeroOutputs = true))
  }
}
