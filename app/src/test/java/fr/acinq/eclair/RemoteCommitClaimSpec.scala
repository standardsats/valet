package fr.acinq.eclair

import fr.acinq.bitcoin.Crypto.PrivateKey
import fr.acinq.bitcoin.DeterministicWallet._
import fr.acinq.bitcoin._
import fr.acinq.eclair.blockchain.fee.{FeeEstimator, FeeratePerKw}
import fr.acinq.eclair.channel.Helpers.{Closing, Funding}
import fr.acinq.eclair.channel._
import fr.acinq.eclair.crypto.ShaChain
import fr.acinq.eclair.transactions.Transactions.{ClaimHtlcSuccessTx, ClaimHtlcTimeoutTx, CommitTx, InputInfo, TransactionWithInputInfo}
import fr.acinq.eclair.transactions.{CommitmentSpec, IncomingHtlc, OutgoingHtlc}
import fr.acinq.eclair.wire.{NodeAddress, OnionRoutingPacket, UpdateAddHtlc, UpdateFulfillHtlc}
import immortan.RemoteNodeInfo
import org.junit.Assert.{assertEquals, assertTrue}
import org.junit.Test
import scodec.bits.ByteVector

import scala.util.Try

class RemoteCommitClaimSpec {
  def key(fill: Int): PrivateKey = PrivateKey(ByteVector32(ByteVector.fill(32)(fill.toByte)))

  val channelId: ByteVector32 = ByteVector32.One
  val keys: ChannelKeys = ChannelKeys.fromPath(generate(ByteVector.fill(32)(1)), KeyPath("m/1'/2'"))

  // They have funded the channel, so they pay the fee of a commit tx and our main output has the whole of our balance
  val localParams: LocalParams = LocalParams(keys, dustLimit = Satoshi(546L), maxHtlcValueInFlightMsat = UInt64(1000000000L), channelReserve = Satoshi(10000L), htlcMinimum = MilliSatoshi(1L),
    toSelfDelay = CltvExpiryDelta(144), maxAcceptedHtlcs = 30, isFunder = false, defaultFinalScriptPubKey = Script.write(Script pay2wpkh key(10).publicKey), walletStaticPaymentBasepoint = key(11).publicKey)

  val remoteParams: RemoteParams = RemoteParams(dustLimit = Satoshi(546L), maxHtlcValueInFlightMsat = UInt64(1000000000L), channelReserve = Satoshi(10000L), htlcMinimum = MilliSatoshi(1L), toSelfDelay = CltvExpiryDelta(144),
    maxAcceptedHtlcs = 30, fundingPubKey = key(20).publicKey, revocationBasepoint = key(21).publicKey, paymentBasepoint = key(22).publicKey, delayedPaymentBasepoint = key(23).publicKey, htlcBasepoint = key(24).publicKey)

  val commitInput: InputInfo = Funding.makeFundingInputInfo(ByteVector32.One, 0, Satoshi(1000000L), keys.fundingKey.publicKey, remoteParams.fundingPubKey)
  val feeEstimator: FeeEstimator = new FeeEstimator { def getFeeratePerKw(target: Int): FeeratePerKw = FeeratePerKw(Satoshi(2500L)) }

  def add(id: Long, amount: MilliSatoshi, preimage: ByteVector32): UpdateAddHtlc =
    UpdateAddHtlc(channelId, id, amount, Crypto.sha256(preimage), CltvExpiry(500000L), OnionRoutingPacket(0, ByteVector.fill(33)(2), ByteVector.empty, ByteVector32.Zeroes))

  // Their commit tx with an HTLC which they offer and we have a preimage for, and with an HTLC which we offer: these are claimed with a preimage and after a timeout
  def claimsOfTheirCommit(channelType: SupportedChannelType, ourBalance: MilliSatoshi, htlcAmount: MilliSatoshi, seed: Int): (Transaction, List[TransactionWithInputInfo]) = {
    val (preimage1, preimage2) = (ByteVector32(ByteVector.fill(32)(seed.toByte)), ByteVector32(ByteVector.fill(32)(seed.toByte).update(0, 1.toByte)))
    val (theirs, ours) = (add(0L, htlcAmount, preimage1), add(0L, htlcAmount, preimage2))
    // Each commit tx has its own point, keys in scripts of its outputs are made with this point
    val remotePoint = key(100 + seed).publicKey

    val features = ChannelFeatures.fromChannelType(channelType)
    val spec = CommitmentSpec(FeeratePerKw(Satoshi(2500L)), toLocal = MilliSatoshi(1000000000L) - ourBalance - htlcAmount * 2, toRemote = ourBalance, htlcs = Set(OutgoingHtlc(theirs), IncomingHtlc(ours)))
    val commitTx = NormalCommits.makeRemoteTxs(features, 1L, localParams, remoteParams, commitInput, remotePoint, spec)._1.tx
    val remoteCommit = RemoteCommit(1L, spec, commitTx.txid, remotePoint)

    val cs = NormalCommits(channelFlags = 0, channelId, features, remoteNextCommitInfo = Right(remotePoint), ShaChain.init, updateOpt = None, postCloseOutgoingResolvedIds = Set.empty,
      RemoteNodeInfo(key(40).publicKey, NodeAddress.unresolved(9735, 127, 0, 0, 1), "peer"), localParams, remoteParams, LocalCommit(0L, spec, PublishableTxs(CommitTx(commitInput, commitTx), Nil)), remoteCommit,
      LocalChanges(proposed = Nil, signed = UpdateFulfillHtlc(channelId, theirs.id, preimage1) :: Nil), RemoteChanges(proposed = Nil, acked = Nil), localNextHtlcId = 1L, remoteNextHtlcId = 1L, commitInput)

    (commitTx, Closing.claimRemoteHtlcOutputs(cs, remoteCommit, commitTx, feeEstimator))
  }

  def spendsItsHtlcOutput(commitTx: Transaction, claim: TransactionWithInputInfo): Boolean = {
    val spent = commitTx.txOut(claim.tx.txIn.head.outPoint.index.toInt)
    val isValid = Try(Transaction.correctlySpends(claim.tx, commitTx :: Nil, ScriptFlags.STANDARD_SCRIPT_VERIFY_FLAGS)).isSuccess
    isValid && spent.publicKeyScript == Script.write(Script pay2wsh claim.input.redeemScript)
  }

  @Test
  def htlcOutputsOfTheirCommitAreClaimed: Unit =
    for (channelType <- ChannelTypes.StaticRemoteKeyOnly :: ChannelTypes.AnchorOutputs :: ChannelTypes.AnchorOutputsZeroFeeHtlcTx :: Nil) {
      val (commitTx, claims) = claimsOfTheirCommit(channelType, ourBalance = MilliSatoshi(300000000L), htlcAmount = MilliSatoshi(50000000L), seed = 1)
      assertEquals(1, claims.count(_.isInstanceOf[ClaimHtlcSuccessTx]))
      assertEquals(1, claims.count(_.isInstanceOf[ClaimHtlcTimeoutTx]))
      assertTrue(s"$channelType: a claim does not spend its HTLC output", claims.forall(claim => spendsItsHtlcOutput(commitTx, claim)))
    }

  @Test
  def htlcOutputsAreClaimedWhenOurMainOutputHasTheSameAmount: Unit =
    // Outputs of a commit tx are ordered by amount and then by script, so with equal amounts an order of our main output and HTLC outputs depends on a preimage
    for (channelType <- ChannelTypes.StaticRemoteKeyOnly :: ChannelTypes.AnchorOutputs :: ChannelTypes.AnchorOutputsZeroFeeHtlcTx :: Nil) {
      val failed = (1 to 24).filterNot { seed =>
        val (commitTx, claims) = claimsOfTheirCommit(channelType, ourBalance = MilliSatoshi(50000000L), htlcAmount = MilliSatoshi(50000000L), seed)
        claims.size == 2 && claims.forall(claim => spendsItsHtlcOutput(commitTx, claim))
      }

      assertTrue(s"$channelType: claims do not spend their HTLC outputs for seeds $failed", failed.isEmpty)
    }
}
