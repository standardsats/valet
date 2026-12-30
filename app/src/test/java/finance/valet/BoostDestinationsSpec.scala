package finance.valet

import fr.acinq.bitcoin.DeterministicWallet.{derivePublicKey, generate}
import fr.acinq.bitcoin._
import fr.acinq.eclair._
import fr.acinq.eclair.blockchain.EclairWallet
import fr.acinq.eclair.blockchain.electrum.ElectrumWallet.CompleteTransactionResponse
import fr.acinq.eclair.blockchain.electrum.ElectrumClient.{TransactionHistoryItem, computeScriptHash}
import fr.acinq.eclair.blockchain.electrum.{Blockchain, ElectrumData, ElectrumWalletType, SentTx}
import fr.acinq.eclair.blockchain.fee.FeeratePerKw
import org.junit.Assert.{assertEquals, assertFalse, assertTrue}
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

  // A user has agreed to one tx, so it is not sent if it can not do its work anymore, and no other one is made in its place
  @Test
  def reviewedTxIsOnlySentIfItStillReplaces: Unit = {
    val ewt = ElectrumWalletType.makeSigningType(EclairWallet.BIP84, generate(ByteVector.fill(32)(7)), Block.LivenetGenesisBlock.hash)
    val key = derivePublicKey(ewt.accountMaster, 0L)
    val script = ewt.writePublicKeyScriptHash(key.publicKey)
    val coins = Transaction(version = 2, txIn = Nil, txOut = TxOut(Satoshi(50000L), script) :: TxOut(Satoshi(60000L), script) :: Nil, lockTime = 0L)

    val empty = ElectrumData(ewt, Blockchain(ewt.chainHash, checkpoints = Vector.empty, headersMap = Map.empty, bestchain = Vector.empty), Vector(key), Vector.empty, Nil, Map.empty, Map.empty, Map.empty, Map.empty, Map.empty)
    val data = empty.copy(transactions = Map(coins.txid -> coins), history = Map(computeScriptHash(script) -> List(TransactionHistoryItem(1, coins.txid))))
    def spend(sequence: Long, amount: Long, indexes: Int*): Transaction = Transaction(version = 2, txIn = for (index <- indexes) yield TxIn(OutPoint(coins, index), ByteVector.empty, sequence), txOut = TxOut(Satoshi(amount), script) :: Nil, lockTime = 0L)

    // A replacement takes one more coin to pay a higher fee
    val sent = spend(EclairWallet.OPT_IN_FULL_RBF, 49000L, 0)
    val replacement = spend(EclairWallet.OPT_IN_FULL_RBF, 100000L, 0, 1)
    val reviewed = HubActivity.ReviewedReplacement(FeeratePerKw(Satoshi(5000L)), CompleteTransactionResponse(Map.empty, data, replacement, Satoshi(10000L)))

    def withSent(sentTxs: SentTx*): ElectrumData = data.copy(sentTxs = sentTxs.toList)
    assertTrue(reviewed.canStillReplace(sent, withSent(SentTx(sent))))
    // This coin was taken by another payment while a user was looking at a replacement
    val payment = spend(EclairWallet.OPT_IN_FULL_RBF, 59000L, 1)
    assertFalse(reviewed.canStillReplace(sent, withSent(SentTx(sent), SentTx(payment))))

    // A tx with a final sequence is only replaced while nobody has it
    val funding = spend(TxIn.SEQUENCE_FINAL, 49000L, 0)
    assertTrue(reviewed.canStillReplace(funding, withSent(SentTx(funding, SentTx.NOT_SEEN))))
    assertFalse(reviewed.canStillReplace(funding, withSent(SentTx(funding, SentTx.SEEN))))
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
