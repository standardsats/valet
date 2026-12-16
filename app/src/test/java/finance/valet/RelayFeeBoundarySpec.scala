package finance.valet

import fr.acinq.bitcoin.DeterministicWallet._
import fr.acinq.bitcoin._
import fr.acinq.eclair.MilliSatoshiLong
import fr.acinq.eclair.blockchain.EclairWallet
import fr.acinq.eclair.blockchain.electrum.ElectrumClient.UnspentItem
import fr.acinq.eclair.blockchain.electrum._
import fr.acinq.eclair.blockchain.fee.{FeeratePerByte, FeeratePerKw}
import org.junit.Assert.{assertEquals, assertTrue}
import org.junit.Test
import scodec.bits.ByteVector

class RelayFeeBoundarySpec {
  private val master = generate(ByteVector.fill(32)(7))
  private val ewt: ElectrumWalletType = ElectrumWalletType.makeSigningType(EclairWallet.BIP84, master, Block.SignetGenesisBlock.hash)
  private val chain: Blockchain = Blockchain.fromGenesisBlock(Block.SignetGenesisBlock.hash, Block.SignetGenesisBlock.header)

  private val receiveKey = derivePublicKey(ewt.accountMaster, 0L)
  private val changeKey = derivePublicKey(ewt.changeMaster, 0L)

  private val data = ElectrumData(
    ewt = ewt,
    blockchain = chain,
    accountKeys = Vector(receiveKey),
    changeKeys = Vector(changeKey),
    excludedOutPoints = Nil,
    status = Map.empty,
    transactions = Map.empty,
    overriddenPendingTxids = Map.empty,
    history = Map.empty,
    proofs = Map.empty
  )

  private val inputAmount = 20000L.sat
  private val prevOutPoint = OutPoint(ByteVector32.One, index = 0)
  private val prevTxOut = TxOut(inputAmount, ewt.computePublicKeyScript(receiveKey.publicKey))
  private val usable = Seq(Utxo(receiveKey, UnspentItem(prevOutPoint.txid, txPos = prevOutPoint.index.toInt, value = inputAmount.toLong, height = 1L)))

  // Recipient script intentionally uses P2WSH to exercise a stable tx-size boundary in the builder.
  private val recipientScript = Script.write(Script.pay2wsh(ByteVector32(ByteVector.fill(32)(3))))
  private val recipientAmount = 10000L.sat

  private def expectedCeilFee(vsize: Int, feeratePerKwSat: Long): Satoshi = {
    val feeSat = (BigInt(vsize) * BigInt(feeratePerKwSat) + 249) / 250
    feeSat.toLong.sat
  }

  @Test
  def completeTransactionAtNominalOneSatPerVBytePaysCeilVirtualFeeAndCorrectlySpends: Unit = {
    val draft = Transaction(version = 2, txIn = Nil, txOut = TxOut(recipientAmount, recipientScript) :: Nil, lockTime = 0)
    val targetRate = FeeratePerKw(FeeratePerByte(1000L.msat)) // 1.000 sat/vB

    val response = data.completeTransaction(
      tx = draft,
      feeRatePerKw = targetRate,
      dustLimit = 546L.sat,
      sequenceFlag = TxIn.SEQUENCE_FINAL,
      usableInUtxos = usable
    ).get

    val signedTx = response.tx
    val actualWeight = signedTx.weight(Protocol.PROTOCOL_VERSION)
    val actualVsize = (actualWeight + 3) / 4
    val feeByInputsMinusOutputs = inputAmount - signedTx.txOut.map(_.amount).sum

    assertTrue("real builder tx weight should stay signed and non-trivial", actualWeight >= 500)
    assertEquals("real builder tx vsize seam", 153, actualVsize)
    assertEquals("response fee must match input-minus-outputs", feeByInputsMinusOutputs, response.fee)
    assertEquals("1 sat/vB must pay ceil(vsize*rate)", expectedCeilFee(actualVsize, targetRate.toLong), feeByInputsMinusOutputs)

    Transaction.correctlySpends(signedTx, previousOutputs = Map(prevOutPoint -> prevTxOut), ScriptFlags.STANDARD_SCRIPT_VERIFY_FLAGS)
  }

  @Test
  def completeTransactionAllowsFractionalFeeRateBelowOneSatPerVByte: Unit = {
    val draft = Transaction(version = 2, txIn = Nil, txOut = TxOut(recipientAmount, recipientScript) :: Nil, lockTime = 0)
    val targetRate = FeeratePerKw(FeeratePerByte(500L.msat)) // 0.500 sat/vB

    val response = data.completeTransaction(
      tx = draft,
      feeRatePerKw = targetRate,
      dustLimit = 546L.sat,
      sequenceFlag = TxIn.SEQUENCE_FINAL,
      usableInUtxos = usable
    ).get

    val signedTx = response.tx
    val actualVsize = (signedTx.weight(Protocol.PROTOCOL_VERSION) + 3) / 4
    val feeByInputsMinusOutputs = inputAmount - signedTx.txOut.map(_.amount).sum

    assertEquals("fractional rate must still ceil virtual-size fee", expectedCeilFee(actualVsize, targetRate.toLong), feeByInputsMinusOutputs)
    assertTrue("fractional control must stay below implicit 1 sat/vB floor", feeByInputsMinusOutputs < actualVsize.sat)
  }

  @Test
  def spendAllUsesSameVirtualSizeCeilRoundingAndCorrectlySpends: Unit = {
    val targetRate = FeeratePerKw(FeeratePerByte(1000L.msat)) // 1.000 sat/vB

    val response = data.spendAll(
      restPubKeyScript = recipientScript,
      strictPubKeyScriptsToAmount = Map.empty,
      usableInUtxos = usable,
      extraOutUtxos = Nil,
      feeRatePerKw = targetRate,
      dustLimit = 546L.sat,
      sequenceFlag = TxIn.SEQUENCE_FINAL
    ).get

    val signedTx = response.tx
    val actualVsize = (signedTx.weight(Protocol.PROTOCOL_VERSION) + 3) / 4
    val feeByInputsMinusOutputs = inputAmount - signedTx.txOut.map(_.amount).sum

    assertEquals("spendAll response fee must match input-minus-outputs", feeByInputsMinusOutputs, response.fee)
    assertEquals("spendAll must use ceil(vsize*rate)", expectedCeilFee(actualVsize, targetRate.toLong), response.fee)

    Transaction.correctlySpends(signedTx, previousOutputs = Map(prevOutPoint -> prevTxOut), ScriptFlags.STANDARD_SCRIPT_VERIFY_FLAGS)
  }

  @Test
  def negativeFeeRateMustFailInsteadOfProducingNegativeFee: Unit = {
    val draft = Transaction(version = 2, txIn = Nil, txOut = TxOut(recipientAmount, recipientScript) :: Nil, lockTime = 0)
    val negativeRate = FeeratePerKw((-1L).sat)

    assertTrue(
      "completeTransaction must reject negative feerate",
      data.completeTransaction(
        tx = draft,
        feeRatePerKw = negativeRate,
        dustLimit = 546L.sat,
        sequenceFlag = TxIn.SEQUENCE_FINAL,
        usableInUtxos = usable
      ).isFailure
    )

    assertTrue(
      "spendAll must reject negative feerate",
      data.spendAll(
        restPubKeyScript = recipientScript,
        strictPubKeyScriptsToAmount = Map.empty,
        usableInUtxos = usable,
        extraOutUtxos = Nil,
        feeRatePerKw = negativeRate,
        dustLimit = 546L.sat,
        sequenceFlag = TxIn.SEQUENCE_FINAL
      ).isFailure
    )
  }

  @Test
  def veryHighFeeRateMustFailInsteadOfOverflowingIntoNegativeConversion: Unit = {
    val draft = Transaction(version = 2, txIn = Nil, txOut = TxOut(recipientAmount, recipientScript) :: Nil, lockTime = 0)
    val hugeRate = FeeratePerKw(Long.MaxValue.sat)

    assertTrue(
      "completeTransaction must fail on impossible huge feerate with available funds",
      data.completeTransaction(
        tx = draft,
        feeRatePerKw = hugeRate,
        dustLimit = 546L.sat,
        sequenceFlag = TxIn.SEQUENCE_FINAL,
        usableInUtxos = usable
      ).isFailure
    )

    assertTrue(
      "spendAll must fail on impossible huge feerate with available funds",
      data.spendAll(
        restPubKeyScript = recipientScript,
        strictPubKeyScriptsToAmount = Map.empty,
        usableInUtxos = usable,
        extraOutUtxos = Nil,
        feeRatePerKw = hugeRate,
        dustLimit = 546L.sat,
        sequenceFlag = TxIn.SEQUENCE_FINAL
      ).isFailure
    )
  }
}
