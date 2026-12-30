package finance.valet

import fr.acinq.bitcoin.DeterministicWallet.{derivePublicKey, generate}
import fr.acinq.bitcoin._
import fr.acinq.eclair._
import fr.acinq.eclair.blockchain.EclairWallet
import fr.acinq.eclair.blockchain.electrum.ElectrumWallet.CompleteTransactionResponse
import fr.acinq.eclair.blockchain.electrum.{Blockchain, ElectrumData, ElectrumWalletType}
import org.junit.Assert.assertEquals
import org.junit.Test
import scodec.bits._

class BoostDestinationsSpec {
  // Test vectors of BIP173 and BIP350, a genesis address and an address of a P2SH output
  private val mainnetAddresses = Seq("bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4", "bc1qrp33g0q5c5txsp9arysrx4k6zdkfs4nce4xj0gdcccefvpysxf3qccfmv3",
    "bc1p0xlxvlhemja6c4dqv22uapctqupfhlxm9h8z3k2e72q4k9hcz7vqzk5jj0", "1A1zP1eP5QGefi2DMPTfTL5SLmv7DivfNa", "3P14159f73E4gFr7JterCCQh9QjiTjiZrG")

  @Test
  def addressComesFromScript: Unit = {
    for (address <- mainnetAddresses) {
      val script = Script.write(addressToPublicKeyScript(address, Block.LivenetGenesisBlock.hash))
      assertEquals(Some(address), publicKeyScriptToAddress(script, Block.LivenetGenesisBlock.hash))

      for (chainHash <- Seq(Block.Testnet3GenesisBlock.hash, Block.Testnet4GenesisBlock.hash, Block.SignetGenesisBlock.hash, Block.RegtestGenesisBlock.hash)) {
        val testAddress = publicKeyScriptToAddress(script, chainHash).get
        assertEquals(script, Script.write(addressToPublicKeyScript(testAddress, chainHash)))
      }
    }

    // There is no address for a data output, a bare public key, an unknown witness version, a hash of a wrong size and for bytes which are not a script
    for (script <- Seq(hex"6a0401020304", hex"21" ++ ByteVector.fill(33)(2) ++ hex"ac", hex"5220" ++ ByteVector.fill(32)(1), hex"0015" ++ ByteVector.fill(21)(1), hex"4c", ByteVector.empty))
      assertEquals(None, publicKeyScriptToAddress(script, Block.LivenetGenesisBlock.hash))
  }

  @Test
  def everyOutputWhichIsNotOursIsShown: Unit = {
    val ewt = ElectrumWalletType.makeSigningType(EclairWallet.BIP84, generate(ByteVector.fill(32)(7)), Block.LivenetGenesisBlock.hash)
    val (accountKey, changeKey) = (derivePublicKey(ewt.accountMaster, 0L), derivePublicKey(ewt.changeMaster, 0L))
    val data = ElectrumData(ewt, Blockchain(ewt.chainHash, checkpoints = Vector.empty, headersMap = Map.empty, bestchain = Vector.empty),
      Vector(accountKey), Vector(changeKey), Nil, Map.empty, Map.empty, Map.empty, Map.empty, Map.empty)

    val payments = for ((address, idx) <- mainnetAddresses.take(2).zipWithIndex) yield TxOut(Satoshi(1000L + idx), addressToPublicKeyScript(address, ewt.chainHash))
    val opReturn = TxOut(Satoshi(0L), hex"6a0401020304")
    val change = TxOut(Satoshi(5000L), ewt.computePublicKeyScript(changeKey.publicKey))
    val tx = Transaction(version = 2, txIn = Nil, txOut = payments :+ change :+ opReturn, lockTime = 0L)

    val shown = HubActivity.boostDestinations(CompleteTransactionResponse(Map.empty, data, tx, Satoshi(100L))).map(destination => destination.raw -> destination.amount)
    assertEquals(Seq(mainnetAddresses.head -> Some(1000000L.msat), mainnetAddresses(1) -> Some(1001000L.msat), "6a0401020304" -> Some(0L.msat)), shown)
  }
}
