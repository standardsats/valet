package fr.acinq.eclair

import fr.acinq.bitcoin.Crypto.PrivateKey
import fr.acinq.bitcoin.DeterministicWallet._
import fr.acinq.bitcoin._
import fr.acinq.eclair.blockchain.fee.{FeeEstimator, FeeTargets, FeeratePerKw, OnChainFeeConf}
import fr.acinq.eclair.channel.Helpers.{Closing, Funding}
import fr.acinq.eclair.channel._
import fr.acinq.eclair.crypto.ShaChain
import fr.acinq.eclair.transactions.Transactions.{DefaultCommitmentFormat, InputInfo, PlaceHolderSig, ZeroFeeHtlcTxAnchorOutputsCommitmentFormat}
import fr.acinq.eclair.transactions.{CommitmentSpec, IncomingHtlc, OutgoingHtlc}
import fr.acinq.eclair.wire._
import immortan.{ChannelNormal, LNParams, RemoteNodeInfo}
import org.junit.Assert.{assertEquals, assertFalse, assertTrue}
import org.junit.Test
import scodec.bits.ByteVector

import scala.util.Try

class ZeroFeeHtlcTxSpec {
  def key(fill: Int): PrivateKey = PrivateKey(ByteVector32(ByteVector.fill(32)(fill.toByte)))

  val channelId: ByteVector32 = ByteVector32.One
  val keys: ChannelKeys = ChannelKeys.fromPath(generate(ByteVector.fill(32)(1)), KeyPath("m/1'/2'"))

  val localParams: LocalParams = LocalParams(keys, dustLimit = Satoshi(546L), maxHtlcValueInFlightMsat = UInt64(1000000000L), channelReserve = Satoshi(10000L), htlcMinimum = MilliSatoshi(1L),
    toSelfDelay = CltvExpiryDelta(144), maxAcceptedHtlcs = 30, isFunder = true, defaultFinalScriptPubKey = Script.write(Script pay2wpkh key(10).publicKey), walletStaticPaymentBasepoint = key(11).publicKey)

  val remoteParams: RemoteParams = RemoteParams(dustLimit = Satoshi(546L), maxHtlcValueInFlightMsat = UInt64(1000000000L), channelReserve = Satoshi(10000L), htlcMinimum = MilliSatoshi(1L), toSelfDelay = CltvExpiryDelta(144),
    maxAcceptedHtlcs = 30, fundingPubKey = key(20).publicKey, revocationBasepoint = key(21).publicKey, paymentBasepoint = key(22).publicKey, delayedPaymentBasepoint = key(23).publicKey, htlcBasepoint = key(24).publicKey)

  val feeConf: OnChainFeeConf = OnChainFeeConf(FeeTargets(fundingBlockTarget = 6, commitmentBlockTarget = 6, mutualCloseBlockTarget = 6, claimMainBlockTarget = 6), new FeeEstimator { def getFeeratePerKw(target: Int): FeeratePerKw = FeeratePerKw(Satoshi(2500L)) })
  val commitInput: InputInfo = Funding.makeFundingInputInfo(ByteVector32.One, 0, Satoshi(1000000L), keys.fundingKey.publicKey, remoteParams.fundingPubKey)

  def add(amount: MilliSatoshi, preimage: ByteVector32): UpdateAddHtlc =
    UpdateAddHtlc(channelId, 0L, amount, Crypto.sha256(preimage), CltvExpiry(500000L), OnionRoutingPacket(0, ByteVector.fill(33)(2), ByteVector.empty, ByteVector32.Zeroes))

  // Fees of HTLC txs which we publish after our commit tx: one for an HTLC which we offer, one for an HTLC which we have a preimage for
  def feesOfOurHtlcTxs(channelType: SupportedChannelType): List[Satoshi] = {
    val (ours, theirs) = (add(MilliSatoshi(50000000L), ByteVector32.Zeroes), add(MilliSatoshi(60000000L), ByteVector32.One))
    val features = ChannelFeatures.fromChannelType(channelType)
    val spec = CommitmentSpec(FeeratePerKw(Satoshi(2500L)), toLocal = MilliSatoshi(590000000L), toRemote = MilliSatoshi(300000000L), htlcs = Set(OutgoingHtlc(ours), IncomingHtlc(theirs)))
    val (commitTx, timeoutTxs, successTxs) = NormalCommits.makeLocalTxs(features, 0L, localParams, remoteParams, commitInput, keys.commitmentPoint(0L), spec)
    val htlcTxsAndSigs = for (info <- timeoutTxs.toList ++ successTxs) yield HtlcTxAndSigs(info, PlaceHolderSig, PlaceHolderSig)

    val cs = NormalCommits(channelFlags = 0, channelId, features, remoteNextCommitInfo = Right(key(30).publicKey), ShaChain.init, updateOpt = None, postCloseOutgoingResolvedIds = Set.empty,
      RemoteNodeInfo(key(40).publicKey, NodeAddress.unresolved(9735, 127, 0, 0, 1), "peer"), localParams, remoteParams, LocalCommit(0L, spec, PublishableTxs(commitTx, htlcTxsAndSigs)), RemoteCommit(0L, spec, ByteVector32.Zeroes, key(30).publicKey),
      LocalChanges(proposed = Nil, signed = UpdateFulfillHtlc(channelId, theirs.id, ByteVector32.One) :: Nil), RemoteChanges(proposed = Nil, acked = Nil), localNextHtlcId = 1L, remoteNextHtlcId = 1L, commitInput)

    val published = Closing.claimCurrentLocalCommitTxOutputs(cs, commitTx.tx, feeConf)
    assertEquals(1, published.htlcTimeoutTxs.size)
    assertEquals(1, published.htlcSuccessTxs.size)

    for (htlcTx <- published.htlcTimeoutTxs ++ published.htlcSuccessTxs)
      yield commitTx.tx.txOut(htlcTx.txIn.head.outPoint.index.toInt).amount - htlcTx.txOut.map(_.amount).sum
  }

  @Test
  def htlcTxsOfOurCommitPayForThemselves: Unit =
    for (channelType <- ChannelTypes.StaticRemoteKeyOnly :: ChannelTypes.AnchorOutputs :: Nil)
      assertTrue(s"$channelType: an HTLC tx has no fee", feesOfOurHtlcTxs(channelType).forall(_ >= Satoshi(1500L)))

  @Test
  def zeroFeeHtlcTxsAreNotOfferedForNewChannels: Unit = {
    // Such an HTLC tx has no fee at all, it needs more inputs to get into a mempool and we can not add them: so after our force-close we could not get our HTLCs
    assertEquals(List(Satoshi(0L), Satoshi(0L)), feesOfOurHtlcTxs(ChannelTypes.AnchorOutputsZeroFeeHtlcTx))

    val ours = LNParams.createInit.features
    val theirs: Features[InitFeature] = Features(Features.StaticRemoteKey -> FeatureSupport.Optional, Features.AnchorOutputs -> FeatureSupport.Optional,
      Features.AnchorOutputsZeroFeeHtlcTx -> FeatureSupport.Optional, Features.ChannelType -> FeatureSupport.Optional)

    assertFalse(ours.hasFeature(Features.AnchorOutputsZeroFeeHtlcTx))
    // We open a channel
    assertEquals(Some(ChannelTypes.AnchorOutputs), ChannelFeatures.pickChannelFeatures(ours, theirs).channelType_opt)
    assertEquals(DefaultCommitmentFormat, ChannelFeatures.pickChannelFeatures(ours, theirs.copy(activated = theirs.activated - Features.AnchorOutputs)).commitmentFormat)
    // They open a channel and ask for this type: we pick none for it, so their offer is declined
    val picked = ChannelFeatures.pickChannelFeatures(ours, theirs, Some(ChannelTypes.AnchorOutputsZeroFeeHtlcTx))
    assertFalse(picked.commitmentFormat == ZeroFeeHtlcTxAnchorOutputsCommitmentFormat)
    assertTrue(Try(Helpers.validateChannelType(ByteVector32.Zeroes, Some(ChannelTypes.AnchorOutputsZeroFeeHtlcTx), picked)).isFailure)
    // A type which we take is not declined
    val pickedAnchors = ChannelFeatures.pickChannelFeatures(ours, theirs, Some(ChannelTypes.AnchorOutputs))
    Helpers.validateChannelType(ByteVector32.Zeroes, Some(ChannelTypes.AnchorOutputs), pickedAnchors)
  }

  // A peer offers a channel of a given type: this returns what a peer gets back, a result of handling an offer, and a state of our channel after that
  def replyToOffer(channelType: ChannelType): (Vector[LightningMessage], Try[Unit], Int) = {
    val theirs: Features[InitFeature] = Features(Features.StaticRemoteKey -> FeatureSupport.Optional, Features.AnchorOutputs -> FeatureSupport.Optional,
      Features.AnchorOutputsZeroFeeHtlcTx -> FeatureSupport.Optional, Features.ChannelType -> FeatureSupport.Optional)

    val open = OpenChannel(Block.RegtestGenesisBlock.hash, channelId, fundingSatoshis = Satoshi(1000000L), pushMsat = MilliSatoshi(0L), remoteParams.dustLimit, remoteParams.maxHtlcValueInFlightMsat,
      remoteParams.channelReserve, remoteParams.htlcMinimum, FeeratePerKw(Satoshi(2500L)), remoteParams.toSelfDelay, remoteParams.maxAcceptedHtlcs, remoteParams.fundingPubKey, remoteParams.revocationBasepoint,
      remoteParams.paymentBasepoint, remoteParams.delayedPaymentBasepoint, remoteParams.htlcBasepoint, key(30).publicKey, channelFlags = 0, TlvStream[OpenChannelTlv](ChannelTlv.ChannelTypeTlv(channelType)))

    var sent = Vector.empty[LightningMessage]
    val chan = new ChannelNormal(null) {
      def SEND(messages: LightningMessage*): Unit = sent ++= messages
      def STORE(data1: PersistentChannelData): PersistentChannelData = data1
    }

    val picked = ChannelFeatures.pickChannelFeatures(LNParams.createInit.features, theirs, open.channelType_opt)
    val info = RemoteNodeInfo(key(40).publicKey, NodeAddress.unresolved(9735, 127, 0, 0, 1), "peer")
    val result = Try(chan doProcess INPUT_INIT_FUNDEE(info, localParams.copy(isFunder = false), Init(theirs), picked, open))
    (sent, result, chan.state)
  }

  @Test
  def peerIsToldWhyItsChannelIsDeclined: Unit = {
    val unknownType = ChannelTypes.UnsupportedChannelType(Features(Features.StaticRemoteKey -> FeatureSupport.Mandatory, Features.Wumbo -> FeatureSupport.Mandatory))

    for (channelType <- ChannelTypes.AnchorOutputsZeroFeeHtlcTx :: unknownType :: Nil) {
      val (sent, result, state) = replyToOffer(channelType)
      // An error is the only message, it has an id of their offer and tells why it is declined
      assertEquals(Vector(Fail(channelId, "A declined peer offered unsafe channel type")), sent)
      assertTrue(LightningMessageCodecs.lightningMessageCodec.encode(sent.head).isSuccessful)
      // This is what a user is told about, and a channel goes no further
      assertEquals(Some(InvalidChannelType(channelId, channelType)), result.failed.toOption)
      assertEquals(-1, state)
    }
  }

  @Test
  def channelOfOtherTypeIsAccepted: Unit =
    for (channelType <- ChannelTypes.AnchorOutputs :: ChannelTypes.StaticRemoteKeyOnly :: Nil) {
      val (sent, result, _) = replyToOffer(channelType)
      assertTrue(s"$channelType: $result", result.isSuccess)
      assertEquals(Vector(Some(channelType)), sent.collect { case accept: AcceptChannel => accept.tlvStream.get[ChannelTlv.ChannelTypeTlv].map(_.channelType) })
      assertEquals(1, sent.size)
    }
}
