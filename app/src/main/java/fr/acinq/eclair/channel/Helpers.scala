package fr.acinq.eclair.channel

import fr.acinq.bitcoin.Crypto.{PrivateKey, PublicKey, ripemd160, sha256}
import fr.acinq.bitcoin.Script._
import fr.acinq.bitcoin._
import fr.acinq.eclair._
import fr.acinq.eclair.blockchain.TxConfirmedAt
import fr.acinq.eclair.blockchain.fee._
import fr.acinq.eclair.crypto.Generators
import fr.acinq.eclair.transactions.DirectedHtlc._
import fr.acinq.eclair.transactions.Scripts._
import fr.acinq.eclair.transactions.Transactions._
import fr.acinq.eclair.transactions._
import fr.acinq.eclair.wire._
import immortan.crypto.Tools.{Any2Some, newFeerate}
import immortan.{ChannelBag, LNParams}
import scodec.bits.ByteVector

import scala.concurrent.Await
import scala.concurrent.duration._
import scala.util.Try


object Helpers {
  // A channel type which they ask for must be the one which we have picked: we pick none for a type which we do not take
  def validateChannelType(temporaryChannelId: ByteVector32, proposed_opt: Option[ChannelType], channelFeatures: ChannelFeatures): Unit =
    (proposed_opt, channelFeatures.channelType_opt) match {
      case (None, None) => ()
      case (Some(proposed: SupportedChannelType), Some(local))
        if proposed == local =>
        ()
      case (Some(proposed), _) =>
        throw InvalidChannelType(temporaryChannelId, proposed)
      case _ =>
        throw MissingChannelType(temporaryChannelId)
    }

  def validateParamsFundee(open: OpenChannel, commits: NormalCommits): Unit = {
    validateChannelType(open.temporaryChannelId, open.channelType_opt, commits.channelFeatures)

    val reserveToFundingRatio = open.channelReserveSatoshis.toLong.toDouble / Math.max(open.fundingSatoshis.toLong, 1L)
    if (reserveToFundingRatio > LNParams.maxReserveToFundingRatio) throw ChannelReserveTooHigh(open.temporaryChannelId, reserveToFundingRatio, LNParams.maxReserveToFundingRatio)
    if (open.maxAcceptedHtlcs < commits.localParams.maxAcceptedHtlcs) throw InvalidMinAcceptedHtlcs(open.temporaryChannelId, open.maxAcceptedHtlcs, commits.localParams.maxAcceptedHtlcs)
    if (open.maxAcceptedHtlcs > LNParams.maxAcceptedHtlcs) throw InvalidMaxAcceptedHtlcs(open.temporaryChannelId, open.maxAcceptedHtlcs, LNParams.maxAcceptedHtlcs)
    if (open.dustLimitSatoshis > open.channelReserveSatoshis) throw DustLimitTooLarge(open.temporaryChannelId, open.dustLimitSatoshis, open.channelReserveSatoshis)
    if (open.dustLimitSatoshis < LNParams.minChanDustLimit) throw DustLimitTooSmall(open.temporaryChannelId, open.dustLimitSatoshis, LNParams.minChanDustLimit)
    if (open.pushMsat > open.fundingSatoshis) throw InvalidPushAmount(open.temporaryChannelId, open.pushMsat, open.fundingSatoshis.toMilliSatoshi)
    if (open.toSelfDelay > LNParams.maxToLocalDelay) throw ToSelfDelayTooHigh(open.temporaryChannelId, open.toSelfDelay, LNParams.maxToLocalDelay)
    if (LNParams.chainHash != open.chainHash) throw InvalidChainHash(open.temporaryChannelId, local = LNParams.chainHash, remote = open.chainHash)
    if (open.feeratePerKw < FeeratePerKw.MinimumLightningFeeratePerKw) throw FeerateTooSmall(open.temporaryChannelId, open.feeratePerKw)

    val minFunding = LNParams.minChanDustLimit * 100
    if (open.fundingSatoshis < minFunding || open.fundingSatoshis > LNParams.maxFundingSatoshis) {
      throw InvalidFundingAmount(open.temporaryChannelId, open.fundingSatoshis, minFunding, LNParams.maxFundingSatoshis)
    }

    newFeerate(LNParams.feeRates.info, commits.localCommit.spec, LNParams.shouldForceClosePaymentFeerateDiff).foreach { localFeeratePerKw =>
      throw FeerateTooDifferent(open.temporaryChannelId, localFeeratePerKw, open.feeratePerKw)
    }

    val (toLocalMsat, toRemoteMsat) = (open.pushMsat, open.fundingSatoshis.toMilliSatoshi - open.pushMsat)
    val invalidReserve = toLocalMsat < open.channelReserveSatoshis && toRemoteMsat < open.channelReserveSatoshis
    if (invalidReserve) throw ChannelReserveNotMet(open.temporaryChannelId, toLocalMsat, toRemoteMsat, open.channelReserveSatoshis)
  }

  def validateParamsFunder(open: OpenChannel, accept: AcceptChannel): Unit = {
    (open.channelType_opt, accept.channelType_opt) match {
      case (None, None) => () // Accept legacy/current fundee-side AcceptChannel that omits ChannelTypeTlv
      case (Some(proposed: SupportedChannelType), Some(received))
        if proposed == received =>
        ()
      case (Some(_), Some(received)) =>
        throw InvalidChannelType(accept.temporaryChannelId, received)
      case _ =>
        throw MissingChannelType(accept.temporaryChannelId)
    }

    val reserveToFundingRatio = accept.channelReserveSatoshis.toLong.toDouble / Math.max(open.fundingSatoshis.toLong, 1)
    if (reserveToFundingRatio > LNParams.maxReserveToFundingRatio) throw ChannelReserveTooHigh(open.temporaryChannelId, reserveToFundingRatio, LNParams.maxReserveToFundingRatio)
    if (accept.channelReserveSatoshis < open.dustLimitSatoshis) throw ChannelReserveBelowOurDustLimit(accept.temporaryChannelId, accept.channelReserveSatoshis, open.dustLimitSatoshis)
    if (open.channelReserveSatoshis < accept.dustLimitSatoshis) throw DustLimitAboveOurChannelReserve(accept.temporaryChannelId, accept.dustLimitSatoshis, open.channelReserveSatoshis)
    if (accept.dustLimitSatoshis > accept.channelReserveSatoshis) throw DustLimitTooLarge(accept.temporaryChannelId, accept.dustLimitSatoshis, accept.channelReserveSatoshis)
    if (accept.maxAcceptedHtlcs > LNParams.maxAcceptedHtlcs) throw InvalidMaxAcceptedHtlcs(accept.temporaryChannelId, accept.maxAcceptedHtlcs, LNParams.maxAcceptedHtlcs)
    if (accept.dustLimitSatoshis < LNParams.minChanDustLimit) throw DustLimitTooSmall(accept.temporaryChannelId, accept.dustLimitSatoshis, LNParams.minChanDustLimit)
    if (accept.maxAcceptedHtlcs < open.maxAcceptedHtlcs) throw InvalidMinAcceptedHtlcs(accept.temporaryChannelId, accept.maxAcceptedHtlcs, open.maxAcceptedHtlcs)
    if (accept.toSelfDelay > LNParams.maxToLocalDelay) throw ToSelfDelayTooHigh(accept.temporaryChannelId, accept.toSelfDelay, LNParams.maxToLocalDelay)
  }

  object Funding {
    def makeFundingInputInfo(fundingTxId: ByteVector32, fundingTxOutputIndex: Int, fundingSatoshis: Satoshi, fundingPubkey1: PublicKey, fundingPubkey2: PublicKey): InputInfo = {
      val fundingScript = multiSig2of2(fundingPubkey1, fundingPubkey2)
      val txOut = TxOut(fundingSatoshis, Script pay2wsh fundingScript)
      val outPoint = OutPoint(fundingTxId, fundingTxOutputIndex)
      InputInfo(outPoint, txOut, Script write fundingScript)
    }

    def makeFirstCommitTxs(channelFeatures: ChannelFeatures, localParams: LocalParams, remoteParams: RemoteParams,
                           fundingAmount: Satoshi, pushMsat: MilliSatoshi, initialFeeratePerKw: FeeratePerKw, fundingTxHash: ByteVector32,
                           fundingTxOutputIndex: Int, remoteFirstPerCommitmentPoint: PublicKey): (CommitmentSpec, CommitTx, CommitmentSpec, CommitTx) = {

      val toLocalMsat = if (localParams.isFunder) fundingAmount.toMilliSatoshi - pushMsat else pushMsat
      val toRemoteMsat = if (localParams.isFunder) pushMsat else fundingAmount.toMilliSatoshi - pushMsat

      val localSpec = CommitmentSpec(feeratePerKw = initialFeeratePerKw, toLocal = toLocalMsat, toRemote = toRemoteMsat)
      val remoteSpec = CommitmentSpec(feeratePerKw = initialFeeratePerKw, toLocal = toRemoteMsat, toRemote = toLocalMsat)

      val localPerCommitmentPoint = localParams.keys.commitmentPoint(index = 0L)
      val commitmentInput = makeFundingInputInfo(fundingTxHash, fundingTxOutputIndex, fundingAmount, localParams.keys.fundingKey.publicKey, remoteParams.fundingPubKey)
      val (remoteCommitTx, _, _) = NormalCommits.makeRemoteTxs(channelFeatures, 0L, localParams, remoteParams, commitmentInput, remoteFirstPerCommitmentPoint, remoteSpec)
      val (localCommitTx, _, _) = NormalCommits.makeLocalTxs(channelFeatures, 0L, localParams, remoteParams, commitmentInput, localPerCommitmentPoint, localSpec)
      (localSpec, localCommitTx, remoteSpec, remoteCommitTx)
    }
  }

  def checkLocalCommit(d: HasNormalCommitments, nextRemoteRevocationNumber: Long): Boolean =
    if (d.commitments.localCommit.index == nextRemoteRevocationNumber + 1) true // We are in sync
    else if (d.commitments.localCommit.index > nextRemoteRevocationNumber + 1) true // Remote is behind: we return true because things are fine on our side
    else if (d.commitments.localCommit.index == nextRemoteRevocationNumber) true // They sent a new commitSig, we have received it but they didn't receive our revocation
    else false // We are behind

  def checkRemoteCommit(d: HasNormalCommitments, nextLocalCommitmentNumber: Long): Boolean = d.commitments.remoteNextCommitInfo match {
    case Left(waitingForRevocation) if nextLocalCommitmentNumber == waitingForRevocation.nextRemoteCommit.index => true // We just sent a new commit_sig but they didn't receive it
    case Left(waitingForRevocation) if nextLocalCommitmentNumber == (waitingForRevocation.nextRemoteCommit.index + 1) => true // We sent a new commitSig, they have received it but we haven't received their revocation
    case Left(waitingForRevocation) if nextLocalCommitmentNumber < waitingForRevocation.nextRemoteCommit.index => true // They are behind: we return true because things are fine on our side
    case pk if pk.isRight && nextLocalCommitmentNumber == (d.commitments.remoteCommit.index + 1) => true // They have acknowledged the last commit_sig we sent
    case pk if pk.isRight && nextLocalCommitmentNumber < (d.commitments.remoteCommit.index + 1) => true // They are behind
    case _ => false // We are behind
  }

  type HashToPreimage = Map[ByteVector32, ByteVector32]

  def extractRevealedPreimages(updates: Iterable[UpdateMessage] = Nil): HashToPreimage =
    updates.collect { case upd: UpdateFulfillHtlc => upd.paymentHash -> upd.paymentPreimage }.toMap

  object Closing {
    sealed trait ClosingType

    case class MutualClose(tx: Transaction) extends ClosingType

    case class LocalClose(localCommit: LocalCommit, localCommitPublished: LocalCommitPublished) extends ClosingType

    sealed trait RemoteClose extends ClosingType {
      def remoteCommitPublished: RemoteCommitPublished

      def remoteCommit: RemoteCommit
    }

    case class CurrentRemoteClose(remoteCommit: RemoteCommit, remoteCommitPublished: RemoteCommitPublished) extends RemoteClose

    case class NextRemoteClose(remoteCommit: RemoteCommit, remoteCommitPublished: RemoteCommitPublished) extends RemoteClose

    case class RevokedClose(revokedCommitPublished: RevokedCommitPublished) extends ClosingType

    case class RecoveryClose(remoteCommitPublished: RemoteCommitPublished) extends ClosingType

    def isClosingTypeAlreadyKnown(c: DATA_CLOSING): Option[ClosingType] = c match {
      case _ if c.localCommitPublished.exists(_.isCommitConfirmed) => LocalClose(c.commitments.localCommit, c.localCommitPublished.get).asSome
      case _ if c.remoteCommitPublished.exists(_.isCommitConfirmed) => CurrentRemoteClose(c.commitments.remoteCommit, c.remoteCommitPublished.get).asSome
      case _ if c.nextRemoteCommitPublished.exists(_.isCommitConfirmed) => NextRemoteClose(c.commitments.remoteNextCommitInfo.left.get.nextRemoteCommit, c.nextRemoteCommitPublished.get).asSome
      case _ if c.futureRemoteCommitPublished.exists(_.isCommitConfirmed) => c.futureRemoteCommitPublished.map(RecoveryClose)
      case _ => c.revokedCommitPublished.find(_.isCommitConfirmed).map(RevokedClose)
    }

    def isValidFinalScriptPubkey(scriptPubKey: ByteVector): Boolean = Try(Script parse scriptPubKey).toOption.exists {
      case (OP_1 | OP_2 | OP_3 | OP_4 | OP_5 | OP_6 | OP_7 | OP_8 | OP_9 | OP_10 | OP_11 | OP_12 | OP_13 | OP_14 | OP_15 | OP_16) :: OP_PUSHDATA(exe, _) :: Nil if 2 <= exe.length && exe.length <= 40 => true
      case OP_DUP :: OP_HASH160 :: OP_PUSHDATA(pubkeyHash, _) :: OP_EQUALVERIFY :: OP_CHECKSIG :: Nil if pubkeyHash.size == 20 => true
      case OP_HASH160 :: OP_PUSHDATA(scriptHash, _) :: OP_EQUAL :: Nil if scriptHash.size == 20 => true
      case OP_0 :: OP_PUSHDATA(pubkeyHash, _) :: Nil if pubkeyHash.size == 20 => true
      case OP_0 :: OP_PUSHDATA(scriptHash, _) :: Nil if scriptHash.size == 32 => true
      case _ => false
    }

    def firstClosingFee(commitments: NormalCommits, localScriptPubkey: ByteVector, remoteScriptPubkey: ByteVector, feeratePerKw: FeeratePerKw): Satoshi = {
      val dummyClosingTx = Transactions.makeClosingTx(commitments.commitInput, localScriptPubkey, remoteScriptPubkey, commitments.localParams.isFunder, 0L.sat, 0L.sat, commitments.localCommit.spec)
      val closingWeight = Transaction.weight(Transactions.addSigs(dummyClosingTx, invalidPubKey, commitments.remoteParams.fundingPubKey, Transactions.PlaceHolderSig, Transactions.PlaceHolderSig).tx)
      Transactions.weight2fee(feeratePerKw, closingWeight)
    }

    def firstClosingFee(commitments: NormalCommits, localScriptPubkey: ByteVector, remoteScriptPubkey: ByteVector, conf: OnChainFeeConf): Satoshi = {
      val feeratePerKw = conf.feeEstimator.getFeeratePerKw(conf.feeTargets.mutualCloseBlockTarget).max(FeeratePerKw.MinimumLightningFeeratePerKw).min(commitments.localCommit.spec.feeratePerKw)
      firstClosingFee(commitments, localScriptPubkey, remoteScriptPubkey, feeratePerKw)
    }

    def nextClosingFee(localClosingFee: Satoshi, remoteClosingFee: Satoshi): Satoshi = (localClosingFee + remoteClosingFee) / 4 * 2

    def makeFirstClosingTx(commitments: NormalCommits, localScriptPubkey: ByteVector, remoteScriptPubkey: ByteVector, conf: OnChainFeeConf): (ClosingTx, ClosingSigned) = {
      val closingFee = firstClosingFee(commitments, localScriptPubkey, remoteScriptPubkey, conf)
      makeClosingTx(commitments, localScriptPubkey, remoteScriptPubkey, closingFee)
    }

    def makeClosingTx(commitments: NormalCommits, localScriptPubkey: ByteVector, remoteScriptPubkey: ByteVector, closingFee: Satoshi): (ClosingTx, ClosingSigned) = {
      require(isValidFinalScriptPubkey(remoteScriptPubkey), "invalid remoteScriptPubkey")
      require(isValidFinalScriptPubkey(localScriptPubkey), "invalid localScriptPubkey")

      val dustLimitSatoshis = commitments.localParams.dustLimit.max(commitments.remoteParams.dustLimit)
      val closingTx = Transactions.makeClosingTx(commitments.commitInput, localScriptPubkey, remoteScriptPubkey, commitments.localParams.isFunder, dustLimitSatoshis, closingFee, commitments.localCommit.spec)
      val localClosingSig = Transactions.sign(closingTx, commitments.localParams.keys.fundingKey.privateKey, TxOwner.Local, commitments.channelFeatures.commitmentFormat)
      val closingSigned = ClosingSigned(commitments.channelId, closingFee, localClosingSig)
      (closingTx, closingSigned)
    }

    def checkClosingSignature(commitments: NormalCommits, localScriptPubkey: ByteVector, remoteScriptPubkey: ByteVector, remote: ClosingSigned): Transaction = {
      val localFundingKey = commitments.localParams.keys.fundingKey.publicKey
      val (closingTx, closingSigned) = makeClosingTx(commitments, localScriptPubkey, remoteScriptPubkey, remote.feeSatoshis)

      // Zero-fee anchor commit txs pay no fee, so the legacy "closing fee <= last commit fee" bound collapses to zero
      // Fall back to bounding the closing fee against the closing tx weight at a generous multiple of the commit feerate
      val lastCommitFeeSatoshi = commitments.commitInput.txOut.amount - commitments.localCommit.publishableTxs.commitTx.tx.txOut.map(_.amount).sum
      val maxAcceptableFee: Satoshi = if (lastCommitFeeSatoshi > 0L.sat) lastCommitFeeSatoshi else {
        val signedDummy = Transactions.addSigs(closingTx, invalidPubKey, commitments.remoteParams.fundingPubKey, Transactions.PlaceHolderSig, Transactions.PlaceHolderSig).tx
        Transactions.weight2fee(commitments.localCommit.spec.feeratePerKw * 5L, Transaction.weight(signedDummy))
      }
      if (remote.feeSatoshis > maxAcceptableFee) throw ChannelTransitionFail(commitments.channelId, remote)

      val isAllUtxosAboveDust = checkClosingDustAmounts(closingTx)
      if (!isAllUtxosAboveDust) throw ChannelTransitionFail(commitments.channelId, remote)

      val signedTx = Transactions.addSigs(closingTx, localFundingKey, commitments.remoteParams.fundingPubKey, closingSigned.signature, remote.signature)
      if (Transactions.checkSpendable(signedTx).isFailure) throw ChannelTransitionFail(commitments.channelId, remote)
      signedTx.tx
    }

    def checkClosingDustAmounts(closingTx: ClosingTx): Boolean = {
      closingTx.tx.txOut.forall { txOut =>
        Try(Script parse txOut.publicKeyScript).toOption.collectFirst {
          case (OP_1 | OP_2 | OP_3 | OP_4 | OP_5 | OP_6 | OP_7 | OP_8 | OP_9 | OP_10 | OP_11 | OP_12 | OP_13 | OP_14 | OP_15 | OP_16) :: OP_PUSHDATA(exe, _) :: Nil if 2 <= exe.length && exe.length <= 40 => txOut.amount >= 354.sat
          case OP_DUP :: OP_HASH160 :: OP_PUSHDATA(pubkeyHash, _) :: OP_EQUALVERIFY :: OP_CHECKSIG :: Nil if pubkeyHash.size == 20 => txOut.amount >= 546.sat
          case OP_HASH160 :: OP_PUSHDATA(scriptHash, _) :: OP_EQUAL :: Nil if scriptHash.size == 20 => txOut.amount >= 540.sat
          case OP_0 :: OP_PUSHDATA(pubkeyHash, _) :: Nil if pubkeyHash.size == 20 => txOut.amount >= 294.sat
          case OP_0 :: OP_PUSHDATA(scriptHash, _) :: Nil if scriptHash.size == 32 => txOut.amount >= 330.sat
        } getOrElse txOut.amount >= 546.sat
      }
    }

    type SkippedOrTxInfo = Either[TxGenerationSkipped, TransactionWithInputInfo]

    private def generateTx(attempt: => SkippedOrTxInfo): Option[TransactionWithInputInfo] =
      Try(attempt) map { case Right(txinfo) => Some(txinfo) case _ => None } getOrElse None

    def claimCurrentLocalCommitTxOutputs(cs: NormalCommits, tx: Transaction, conf: OnChainFeeConf): LocalCommitPublished = {
      require(cs.localCommit.publishableTxs.commitTx.tx.txid == tx.txid, "Txid mismatch, provided tx is not the current local commit tx")

      val localPerCommitmentPoint = cs.localParams.keys.commitmentPoint(cs.localCommit.index)
      val localRevPubkey = Generators.revocationPubKey(cs.remoteParams.revocationBasepoint, localPerCommitmentPoint)
      val localDelayPubkey = Generators.derivePubKey(cs.localParams.keys.delayedPaymentKey.publicKey, localPerCommitmentPoint)
      val feeratePerKwDelayed = conf.feeEstimator.getFeeratePerKw(conf.feeTargets.claimMainBlockTarget)
      val preimages = extractRevealedPreimages(cs.localChanges.all)

      val mainDelayedTx = generateTx {
        val delayedToSig = cs.localParams.keys.sign(_: ClaimLocalDelayedOutputTx, cs.localParams.keys.delayedPaymentKey.privateKey, localPerCommitmentPoint, TxOwner.Local, cs.channelFeatures.commitmentFormat)
        val tx1 = Transactions.makeClaimLocalDelayedOutputTx(tx, cs.localParams.dustLimit, localRevPubkey, cs.remoteParams.toSelfDelay, localDelayPubkey, cs.localParams.defaultFinalScriptPubKey, feeratePerKwDelayed)
        for (claimDelayed <- tx1.right) yield Transactions.addSigs(localSig = delayedToSig(claimDelayed), claimDelayedOutputTx = claimDelayed)
      }

      val htlcTxes = cs.localCommit.publishableTxs.htlcTxsAndSigs.flatMap {
        case HtlcTxAndSigs(info: HtlcSuccessTx, localSig, remoteSig) if preimages.contains(info.paymentHash) => generateTx {
          val info1 = Transactions.addSigs(info, localSig, remoteSig, preimages(info.paymentHash), cs.channelFeatures.commitmentFormat)
          // Incoming htlc for which we have the preimage: we spend it directly
          Right(info1)
        }

        case HtlcTxAndSigs(info: HtlcTimeoutTx, localSig, remoteSig) => generateTx {
          val info1 = Transactions.addSigs(info, localSig, remoteSig, cs.channelFeatures.commitmentFormat)
          // Outgoing htlc: the only thing to do is try to get back our funds after timeout
          Right(info1)
        }

        case _ =>
          None
      }

      val htlcDelayedTxes = htlcTxes.flatMap {
        info: TransactionWithInputInfo =>
          generateTx {
            val delayedToSig = cs.localParams.keys.sign(_: ClaimLocalDelayedOutputTx, cs.localParams.keys.delayedPaymentKey.privateKey, localPerCommitmentPoint, TxOwner.Local, cs.channelFeatures.commitmentFormat)
            val tx1 = Transactions.makeClaimLocalDelayedOutputTx(info.tx, cs.localParams.dustLimit, localRevPubkey, cs.remoteParams.toSelfDelay, localDelayPubkey, cs.localParams.defaultFinalScriptPubKey, feeratePerKwDelayed)
            for (claimDelayed <- tx1.right) yield Transactions.addSigs(localSig = delayedToSig(claimDelayed), claimDelayedOutputTx = claimDelayed)
          }
      }

      val mainDelayedTxOpt = for (info <- mainDelayedTx) yield info.tx
      val htlcDelayedTxesSeq = for (info <- htlcDelayedTxes) yield info.tx
      val successTxs = htlcTxes.collect { case success: HtlcSuccessTx => success.tx }
      val timeoutTxs = htlcTxes.collect { case timeout: HtlcTimeoutTx => timeout.tx }
      LocalCommitPublished(tx, mainDelayedTxOpt, successTxs, timeoutTxs, htlcDelayedTxesSeq)
    }

    def claimRemoteCommitTxOutputs(cs: NormalCommits, remoteCommit: RemoteCommit, tx: Transaction, feeEstimator: FeeEstimator): RemoteCommitPublished = {
      val htlcTxes = claimRemoteHtlcOutputs(cs, remoteCommit, tx, feeEstimator)
      val successTxs = htlcTxes.collect { case success: ClaimHtlcSuccessTx => success.tx }
      val timeoutTxs = htlcTxes.collect { case timeout: ClaimHtlcTimeoutTx => timeout.tx }
      RemoteCommitPublished(tx, claimRemoteMainOutput(cs, tx, feeEstimator), successTxs, timeoutTxs)
    }

    def claimRemoteHtlcOutputs(cs: NormalCommits, remoteCommit: RemoteCommit, tx: Transaction, feeEstimator: FeeEstimator): List[TransactionWithInputInfo] = {
      val remoteCommitTx = NormalCommits.makeRemoteTxs(cs.channelFeatures, remoteCommit.index, cs.localParams, cs.remoteParams, cs.commitInput, remoteCommit.remotePerCommitmentPoint, remoteCommit.spec)._1
      require(remoteCommitTx.tx.txid == tx.txid, "txid mismatch, cannot recompute the current remote commit tx")

      val remoteHtlcPubkey = Generators.derivePubKey(cs.remoteParams.htlcBasepoint, remoteCommit.remotePerCommitmentPoint)
      val localHtlcPubkey = Generators.derivePubKey(cs.localParams.keys.htlcKey.publicKey, remoteCommit.remotePerCommitmentPoint)
      val remoteRevocationPubkey = Generators.revocationPubKey(cs.localParams.keys.revocationKey.publicKey, remoteCommit.remotePerCommitmentPoint)
      val outputs = remoteCommitOutputs(cs, remoteCommit)

      // Remember we are looking at the remote commitment so IN for them is really OUT for us and vice versa

      val format = cs.channelFeatures.commitmentFormat
      val finalScriptPubKey = cs.localParams.defaultFinalScriptPubKey
      val feeratePerKwHtlc = feeEstimator.getFeeratePerKw(target = 3)
      val preimages = extractRevealedPreimages(cs.localChanges.all)

      remoteCommit.spec.htlcs.toList.flatMap {
        case OutgoingHtlc(add: UpdateAddHtlc) if preimages.contains(add.paymentHash) => generateTx {
          // Incoming (seen as outgoing from their side) htlc for which we have the preimage: we spend it directly right away
          val claimToSig = cs.localParams.keys.sign(_: ClaimHtlcSuccessTx, cs.localParams.keys.htlcKey.privateKey, remoteCommit.remotePerCommitmentPoint, TxOwner.Local, format)
          val tx1 = Transactions.makeClaimHtlcSuccessTx(remoteCommitTx.tx, outputs, cs.localParams.dustLimit, localHtlcPubkey, remoteHtlcPubkey, remoteRevocationPubkey, finalScriptPubKey, add, feeratePerKwHtlc, format)
          for (info <- tx1.right) yield Transactions.addSigs(localSig = claimToSig(info), paymentPreimage = preimages(add.paymentHash), claimHtlcSuccessTx = info)
        }

        case IncomingHtlc(add: UpdateAddHtlc) => generateTx {
          // Outgoing (seen as incoming from their side) htlc: the only thing to do is try to get back our funds after timeout
          val claimToSig = cs.localParams.keys.sign(_: ClaimHtlcTimeoutTx, cs.localParams.keys.htlcKey.privateKey, remoteCommit.remotePerCommitmentPoint, TxOwner.Local, format)
          val tx1 = Transactions.makeClaimHtlcTimeoutTx(remoteCommitTx.tx, outputs, cs.localParams.dustLimit, localHtlcPubkey, remoteHtlcPubkey, remoteRevocationPubkey, finalScriptPubKey, add, feeratePerKwHtlc, format)
          for (info <- tx1.right) yield Transactions.addSigs(localSig = claimToSig(info), claimHtlcTimeoutTx = info)
        }

        case _ =>
          None
      }
    }

    // HTLC outputs are found by their position, so these must be the very outputs of their commit tx in the same order: our main output
    // pays to a static wallet key there, with any other key it could change places with an HTLC output which has the same amount
    def remoteCommitOutputs(cs: NormalCommits, remoteCommit: RemoteCommit): CommitmentOutputs = {
      val remoteHtlcPubkey = Generators.derivePubKey(cs.remoteParams.htlcBasepoint, remoteCommit.remotePerCommitmentPoint)
      val localHtlcPubkey = Generators.derivePubKey(cs.localParams.keys.htlcKey.publicKey, remoteCommit.remotePerCommitmentPoint)
      val remoteRevocationPubkey = Generators.revocationPubKey(cs.localParams.keys.revocationKey.publicKey, remoteCommit.remotePerCommitmentPoint)
      val remoteDelayedPaymentPubkey = Generators.derivePubKey(cs.remoteParams.delayedPaymentBasepoint, remoteCommit.remotePerCommitmentPoint)

      makeCommitTxOutputs(!cs.localParams.isFunder, cs.remoteParams.dustLimit, remoteRevocationPubkey, cs.localParams.toSelfDelay,
        remoteDelayedPaymentPubkey, cs.localParams.walletStaticPaymentBasepoint, remoteHtlcPubkey, localHtlcPubkey, cs.remoteParams.fundingPubKey,
        cs.localParams.keys.fundingKey.publicKey, remoteCommit.spec, cs.channelFeatures.commitmentFormat)
    }

    // HTLCs which we have sent and which have outputs in their commit tx, each one comes with its output: an HTLC which is too small to have an output of its own is not found here
    // A peer takes such an output with a preimage, whether we have a tx which takes it back or not
    def outgoingHtlcOutputs(cs: NormalCommits, tx: Transaction): Seq[(UpdateAddHtlc, OutPoint)] = remoteCommitOf(cs, tx).toSeq.flatMap { remoteCommit =>
      // Remember we are looking at the remote commitment so IN for them is really OUT for us
      remoteCommitOutputs(cs, remoteCommit).zipWithIndex.collect { case (CommitmentOutputLink(_, _, CommitmentOutput.InHtlc(htlc)), index) => htlc.add -> OutPoint(tx, index) }
    }

    // HTLCs which a peer has sent to us and which have outputs in a commit tx: we take such an output with a preimage, and a preimage may come long after a channel is closed
    // A payment which we relay is fulfilled by a next node whenever it likes, and a peer takes an output back only after a timeout
    def incomingHtlcOutputs(cs: NormalCommits, tx: Transaction): Seq[(UpdateAddHtlc, OutPoint)] = remoteCommitOf(cs, tx).toSeq.flatMap { remoteCommit =>
      remoteCommitOutputs(cs, remoteCommit).zipWithIndex.collect { case (CommitmentOutputLink(_, _, CommitmentOutput.OutHtlc(htlc)), index) => htlc.add -> OutPoint(tx, index) }
    }

    // The same for our commit tx: each such output has a tx which both sides have signed, it needs a preimage to be sent
    // An info of such a tx has no id of its HTLC, so an HTLC is found by what a script of its output has: a hash and an expiry, and by an amount
    // Parts of one payment may be the same in all of these: each of them gets an output of its own then, whichever it is
    def incomingHtlcOutputs(localCommit: LocalCommit): Seq[(UpdateAddHtlc, OutPoint)] = {
      val infos = localCommit.publishableTxs.htlcTxsAndSigs.collect { case HtlcTxAndSigs(info: HtlcSuccessTx, _, _) => info }
      val sameAdds = localCommit.spec.incomingAdds.toSeq.groupBy(add => (add.paymentHash, add.amountMsat.truncateToSatoshi, add.cltvExpiry.underlying)).toSeq

      sameAdds.flatMap { case ((paymentHash, amount, expiry), adds) =>
        val expirySlice = Scripts.encodeNumber(expiry) :: OP_CHECKLOCKTIMEVERIFY :: Nil
        val outPoints = infos.filter(info => info.paymentHash == paymentHash && info.input.txOut.amount == amount && Script.parse(info.input.redeemScript).containsSlice(expirySlice)).map(_.input.outPoint)
        adds.sortBy(_.id) zip outPoints.sortBy(_.index)
      }
    }

    // Parts of incoming payments which a closed channel can still take with a preimage: each has an output which nobody has taken yet in a commit tx
    // A part which is only in a state of a channel is not one of them: it may be trimmed, or a commit tx which gets to a chain may be another one and have no such HTLC
    def collectibleIncomingHtlcs(closing: DATA_CLOSING): Set[UpdateAddHtlc] = {
      def inOurCommit(lcp: LocalCommitPublished) = incomingHtlcOutputs(closing.commitments.localCommit).collect { case (add, outPoint) if !lcp.irrevocablySpent.contains(outPoint) => add }.toSet
      def inTheirCommit(rcp: RemoteCommitPublished) = incomingHtlcOutputs(closing.commitments, rcp.commitTx).collect { case (add, outPoint) if !rcp.irrevocablySpent.contains(outPoint) => add }.toSet

      val collectible = isClosingTypeAlreadyKnown(closing) match {
        // Once one commit tx is confirmed the others will never be in a chain, and nothing can be taken from their outputs
        case Some(local: LocalClose) => inOurCommit(local.localCommitPublished)
        case Some(remote: RemoteClose) => inTheirCommit(remote.remoteCommitPublished)
        case Some(_) => Set.empty[UpdateAddHtlc]

        case None =>
          // It is not known yet which commit tx gets to a chain, so a part is to have an output in each one which is published
          val published = closing.localCommitPublished.toList.map(inOurCommit) ++ (closing.remoteCommitPublished.toList ++ closing.nextRemoteCommitPublished).map(inTheirCommit)
          val isOtherKindPublished = closing.futureRemoteCommitPublished.nonEmpty || closing.revokedCommitPublished.nonEmpty || closing.mutualClosePublished.nonEmpty
          if (published.isEmpty || isOtherKindPublished) Set.empty[UpdateAddHtlc] else published.reduce(_ intersect _)
      }

      // A preimage is used in a closed channel only for an HTLC which their latest commit tx has, so the same is asked here
      collectible.filter(add => closing.commitments.latestReducedRemoteSpec.findOutgoingHtlcById(add.id).isDefined)
    }

    // A script of such an output has no last block for a preimage, so this is a rule of a wallet and not of a protocol: a channel is not kept forever for an output which nobody takes
    // A peer could take outputs of all these HTLCs back long ago, and a payment which we relay is resolved further well before that, so a preimage which comes now is most likely of no use
    val fulfillWaitBlocks: Int = LNParams.blocksPerDay * 14

    def isTooLateToFulfill(adds: Iterable[UpdateAddHtlc], tip: Long): Boolean = adds.forall(add => tip > add.cltvExpiry.underlying + fulfillWaitBlocks)

    def remoteCommitOf(cs: NormalCommits, tx: Transaction): Option[RemoteCommit] = {
      val remoteCommits = cs.remoteCommit +: cs.remoteNextCommitInfo.left.toSeq.map(_.nextRemoteCommit)
      remoteCommits.find(_.txid == tx.txid)
    }

    // An output of our HTLC is one thing and a payment of that HTLC is another one: a payment may be resolved while its output is still there
    // A preimage resolves every HTLC of its payment, but takes only one output, and a tx which is seen with a preimage may never get into a chain
    // These are outputs which nobody has taken for good, whatever is known about their payments
    def openOutgoingHtlcOutputs(cs: NormalCommits, published: RemoteCommitPublished): Seq[(UpdateAddHtlc, OutPoint)] =
      outgoingHtlcOutputs(cs, published.commitTx).filterNot { case (_, outPoint) => published.irrevocablySpent contains outPoint }

    // Same as above, but only for outputs which no tx of ours takes back after a timeout
    def unclaimedOutgoingHtlcs(cs: NormalCommits, published: RemoteCommitPublished): Seq[(UpdateAddHtlc, OutPoint)] = {
      val claimed = published.claimHtlcTimeoutTxs.flatMap(_.txIn).map(_.outPoint).toSet
      openOutgoingHtlcOutputs(cs, published).filterNot { case (_, outPoint) => claimed contains outPoint }
    }

    // A tx which takes our HTLC back is not made while its fee is more than that HTLC is worth, so it is made here once fees get lower
    // Txs which have been made before stay as they are: these may be in a chain already, and another tx for the same output would never confirm
    def withMissingHtlcTimeoutClaims(cs: NormalCommits, published: RemoteCommitPublished, feeEstimator: FeeEstimator): RemoteCommitPublished = {
      val unclaimed = unclaimedOutgoingHtlcs(cs, published).map { case (_, outPoint) => outPoint }.toSet

      remoteCommitOf(cs, published.commitTx).filter(_ => unclaimed.nonEmpty).map { remoteCommit =>
        val timeoutTxs = claimRemoteHtlcOutputs(cs, remoteCommit, published.commitTx, feeEstimator).collect { case timeout: ClaimHtlcTimeoutTx => timeout.tx }
        published.copy(claimHtlcTimeoutTxs = published.claimHtlcTimeoutTxs ++ timeoutTxs.filter(_.txIn.exists(unclaimed contains _.outPoint)))
      } getOrElse published
    }

    // Outputs of our HTLCs which are not worth a fee of a tx which takes them back, and a timeout of these HTLCs was a day of blocks ago
    // A next node could not hold a payment for that long, so only a peer which does not follow a protocol would take such an output now
    def abandonedOutgoingHtlcs(cs: NormalCommits, published: RemoteCommitPublished, tip: Long): Seq[(UpdateAddHtlc, OutPoint)] =
      if (published.isCommitConfirmed) unclaimedOutgoingHtlcs(cs, published).filter { case (add, _) => tip > add.cltvExpiry.underlying + LNParams.blocksPerDay } else Nil

    // A preimage which arrives after a force-close changes only the HTLC claims: the claim of our main output can be in the chain already,
    // a new claim with another feerate would have another txid and would never confirm, and confirmed spends stay valid
    // A claim of an HTLC which was made before stays too: a timeout tx may be in the chain already, and it is the one which is looked for once it is confirmed
    def withNewHtlcClaims(published: RemoteCommitPublished, recomputed: RemoteCommitPublished): RemoteCommitPublished =
      published.copy(claimMainOutputTx = published.claimMainOutputTx orElse recomputed.claimMainOutputTx,
        claimHtlcSuccessTxs = withNewClaims(published.claimHtlcSuccessTxs, recomputed.claimHtlcSuccessTxs),
        claimHtlcTimeoutTxs = withNewClaims(published.claimHtlcTimeoutTxs, recomputed.claimHtlcTimeoutTxs))

    // The same for our commit tx: txs of HTLCs are signed by both sides and do not change, but txs which take our delayed outputs are made at a current feerate
    // What is known to be in the chain is kept as well, a channel would never be done without that
    def withNewHtlcClaims(published: LocalCommitPublished, recomputed: LocalCommitPublished): LocalCommitPublished =
      published.copy(claimMainDelayedOutputTx = published.claimMainDelayedOutputTx orElse recomputed.claimMainDelayedOutputTx,
        htlcSuccessTxs = withNewClaims(published.htlcSuccessTxs, recomputed.htlcSuccessTxs), htlcTimeoutTxs = withNewClaims(published.htlcTimeoutTxs, recomputed.htlcTimeoutTxs),
        claimHtlcDelayedTxs = withNewClaims(published.claimHtlcDelayedTxs, recomputed.claimHtlcDelayedTxs))

    // Txs which were made before, and new ones for outputs which had no tx
    def withNewClaims(made: List[Transaction], remade: List[Transaction]): List[Transaction] = {
      val claimed = made.flatMap(_.txIn).map(_.outPoint).toSet
      made ++ remade.filterNot(_.txIn.exists(claimed contains _.outPoint))
    }

    // Without anchors our main output in their commit pays our wallet key directly and the wallet picks it up
    // With anchors it is a P2WSH with a 1-block CSV which only we can spend, so it has to be swept into our wallet
    def claimRemoteMainOutput(cs: NormalCommits, commitTx: Transaction, feeEstimator: FeeEstimator): Option[Transaction] = cs.channelFeatures.commitmentFormat match {
      case DefaultCommitmentFormat => None
      case format =>
        val paymentBasepoint = cs.localParams.walletStaticPaymentBasepoint
        val feeratePerKw = feeEstimator.getFeeratePerKw(LNParams.feeRates.info.onChainFeeConf.feeTargets.claimMainBlockTarget)
        val claimTx = Transactions.makeClaimRemoteDelayedOutputTx(commitTx, cs.localParams.dustLimit, paymentBasepoint, cs.localParams.defaultFinalScriptPubKey, feeratePerKw)

        def paymentKey: Option[PrivateKey] = {
          // The built-in wallet gives the basepoint to new channels, so it is searched first
          val (builtIn, others) = LNParams.chainWallets.wallets.partition(_.isBuiltIn)
          (builtIn ++ others).iterator.filter(_.isSigning).flatMap { wallet =>
            val data = Await.result(wallet.getData, 40.seconds).data
            wallet.ewt.privateKeyFor(paymentBasepoint, data.accountKeys ++ data.changeKeys)
          }.toStream.headOption
        }

        claimTx.right.toOption.flatMap { info =>
          val signedClaimOpt = for (privateKey <- paymentKey) yield Transactions.addSigs(info, Transactions.sign(info, privateKey, TxOwner.Local, format)).tx
          if (signedClaimOpt.isEmpty) LNParams.logBag.put("anchor-sweep-no-key", s"channel=${cs.channelId} basepoint=$paymentBasepoint output=${info.input.outPoint}")
          signedClaimOpt
        }
    }

    def claimRevokedRemoteCommitTxOutputs(cs: NormalCommits, commitTx: Transaction, db: ChannelBag, feeEstimator: FeeEstimator): Option[RevokedCommitPublished] = {
      val txnumber = obscuredCommitTxNumber(decodeTxNumber(commitTx.txIn.head.sequence, commitTx.lockTime), !cs.localParams.isFunder, cs.remoteParams.paymentBasepoint, cs.localParams.walletStaticPaymentBasepoint)
      require(txnumber <= 0xffffffffffffL, "txnumber must be lesser than 48 bits long")

      cs.remotePerCommitmentSecrets.getHash(0xFFFFFFFFFFFFL - txnumber).map(PrivateKey.apply).map { remotePerCommitmentSecret =>
        val remoteDelayedPaymentPubkey = Generators.derivePubKey(cs.remoteParams.delayedPaymentBasepoint, remotePerCommitmentSecret.publicKey)
        val remoteRevocationPubkey = Generators.revocationPubKey(cs.localParams.keys.revocationKey.publicKey, remotePerCommitmentSecret.publicKey)
        val localHtlcPubkey = Generators.derivePubKey(cs.localParams.keys.htlcKey.publicKey, remotePerCommitmentSecret.publicKey)
        val remoteHtlcPubkey = Generators.derivePubKey(cs.remoteParams.htlcBasepoint, remotePerCommitmentSecret.publicKey)

        val finalScriptPubKey = cs.localParams.defaultFinalScriptPubKey
        val feeratePerKwPenalty = feeEstimator.getFeeratePerKw(target = 3)

        val mainPenaltyTx = generateTx {
          val claimToSig = cs.localParams.keys.sign(_: MainPenaltyTx, cs.localParams.keys.revocationKey.privateKey, remotePerCommitmentSecret, TxOwner.Local, cs.channelFeatures.commitmentFormat)
          val tx1 = Transactions.makeMainPenaltyTx(commitTx, cs.localParams.dustLimit, remoteRevocationPubkey, finalScriptPubKey, cs.localParams.toSelfDelay, remoteDelayedPaymentPubkey, feeratePerKwPenalty)
          for (info <- tx1.right) yield Transactions.addSigs(revocationSig = claimToSig(info), mainPenaltyTx = info)
        }

        val htlcInfos = db.htlcInfos(txnumber)
        val received = for (info <- htlcInfos) yield Scripts.htlcReceived(remoteHtlcPubkey, localHtlcPubkey, remoteRevocationPubkey, info.hash160, info.cltvExpiry, cs.channelFeatures.commitmentFormat)
        val offered = for (info <- htlcInfos) yield Scripts.htlcOffered(remoteHtlcPubkey, localHtlcPubkey, remoteRevocationPubkey, info.hash160, cs.channelFeatures.commitmentFormat)
        val htlcsRedeemScripts = for (redeemScript <- received ++ offered) yield (Script write pay2wsh(redeemScript), Script write redeemScript)
        val htlcsRedeemScriptsMap = htlcsRedeemScripts.toMap

        val htlcPenaltyTxs = commitTx.txOut.zipWithIndex.toList.flatMap {
          case (txOut, outputIndex) if htlcsRedeemScriptsMap.contains(txOut.publicKeyScript) => generateTx {
            val claimToSig = cs.localParams.keys.sign(_: HtlcPenaltyTx, cs.localParams.keys.revocationKey.privateKey, remotePerCommitmentSecret, TxOwner.Local, cs.channelFeatures.commitmentFormat)
            val tx1 = Transactions.makeHtlcPenaltyTx(commitTx, outputIndex, htlcsRedeemScriptsMap(txOut.publicKeyScript), cs.localParams.dustLimit, cs.localParams.defaultFinalScriptPubKey, feeratePerKwPenalty)
            for (info <- tx1.right) yield Transactions.addSigs(info, claimToSig(info), remoteRevocationPubkey)
          }

          case _ =>
            None
        }

        val punishMain = for (info <- mainPenaltyTx) yield info.tx
        val punishHtlcs = for (info <- htlcPenaltyTxs) yield info.tx

        RevokedCommitPublished(commitTx, claimRemoteMainOutput(cs, commitTx, feeEstimator),
          punishMain, punishHtlcs, claimHtlcDelayedPenaltyTxs = Nil)
      }
    }

    def claimRevokedHtlcTxOutputs(cs: NormalCommits, revokedCommitPublished: RevokedCommitPublished, htlcTx: Transaction, feeEstimator: FeeEstimator): (List[Transaction], RevokedCommitPublished) = {
      val isHtlc = !(revokedCommitPublished.claimMainOutputTx ++ revokedCommitPublished.mainPenaltyTx ++ revokedCommitPublished.htlcPenaltyTxs).map(_.txid).toSet.contains(htlcTx.txid)
      val isSpenFromRevoke = htlcTx.txIn.map(_.outPoint.txid).contains(revokedCommitPublished.commitTx.txid)
      // This is called once for each HTLC output which a tx spends and each time an app is started: an output which has a penalty tx is not punished again
      val punished = revokedCommitPublished.claimHtlcDelayedPenaltyTxs.flatMap(_.txIn).map(_.outPoint).toSet

      if (isHtlc && isSpenFromRevoke) {
        val obscuredTxNumber = decodeTxNumber(revokedCommitPublished.commitTx.txIn.head.sequence, revokedCommitPublished.commitTx.lockTime)
        val txNumber = obscuredCommitTxNumber(obscuredTxNumber, !cs.localParams.isFunder, cs.remoteParams.paymentBasepoint, cs.localParams.walletStaticPaymentBasepoint)

        val penaltyTxs = cs.remotePerCommitmentSecrets.getHash(0xFFFFFFFFFFFFL - txNumber).map(PrivateKey.apply).toList.flatMap { remotePerCommitmentSecret =>
          val remoteRevocationPubkey = Generators.revocationPubKey(cs.localParams.keys.revocationKey.publicKey, remotePerCommitmentSecret.publicKey)
          val remoteDelayedPaymentPubkey = Generators.derivePubKey(cs.remoteParams.delayedPaymentBasepoint, remotePerCommitmentSecret.publicKey)

          val finalScriptPubKey = cs.localParams.defaultFinalScriptPubKey
          val feeratePerKwPenalty = feeEstimator.getFeeratePerKw(target = 2)

          val claimToSig = cs.localParams.keys.sign(_: ClaimHtlcDelayedOutputPenaltyTx, cs.localParams.keys.revocationKey.privateKey, remotePerCommitmentSecret, TxOwner.Local, cs.channelFeatures.commitmentFormat)
          // With anchors they can spend many HTLC outputs of a revoked commit with one tx, each of its outputs is taken with its own penalty tx
          val txs1 = Transactions.makeClaimHtlcDelayedOutputPenaltyTxs(htlcTx, cs.localParams.dustLimit, remoteRevocationPubkey, cs.localParams.toSelfDelay, remoteDelayedPaymentPubkey, finalScriptPubKey, feeratePerKwPenalty)

          txs1.toList.filterNot(_.right.exists(punished contains _.input.outPoint)).flatMap { tx1 =>
            generateTx {
              tx1.right.map { htlcDelayedPenalty =>
                val signedTx = Transactions.addSigs(revocationSig = claimToSig(htlcDelayedPenalty), claimHtlcDelayedPenalty = htlcDelayedPenalty)
                Transaction.correctlySpends(signedTx.tx, inputs = Seq(htlcTx), ScriptFlags.STANDARD_SCRIPT_VERIFY_FLAGS)
                signedTx
              }
            }
          }
        }.map(_.tx)

        val claimHtlcDelayedPenaltyTxs1 = revokedCommitPublished.claimHtlcDelayedPenaltyTxs ++ penaltyTxs
        Tuple2(penaltyTxs, revokedCommitPublished.copy(claimHtlcDelayedPenaltyTxs = claimHtlcDelayedPenaltyTxs1))
      } else Tuple2(Nil, revokedCommitPublished)
    }

    // Outputs of their HTLC tx which our penalty txs take: each one is watched until it is known who has taken it
    def punishedOutputs(revokedCommitPublished: RevokedCommitPublished, htlcTx: Transaction): List[Int] =
      revokedCommitPublished.claimHtlcDelayedPenaltyTxs.flatMap(_.txIn).map(_.outPoint).filter(_.txid == htlcTx.txid).map(_.index.toInt).distinct

    type OurAddAndPreimage = (UpdateAddHtlc, ByteVector32)

    def extractPreimages(cs: NormalCommits, tx: Transaction): Set[OurAddAndPreimage] = {
      val claimHtlcSuccess = tx.txIn.map(_.witness).collect(Scripts.extractPreimageFromClaimHtlcSuccess)
      val htlcSuccess = tx.txIn.map(_.witness).collect(Scripts.extractPreimageFromHtlcSuccess)
      val paymentPreimages = (htlcSuccess ++ claimHtlcSuccess).toSet

      // Our commit tx is not the only one which has our HTLCs: an HTLC which a peer has failed is still in their commit tx until they revoke it,
      // and an HTLC which only we have signed is in their next commit tx only, a peer can publish any of these and take an HTLC with a preimage
      val nextRemoteAdds = cs.remoteNextCommitInfo.left.toSeq.flatMap(_.nextRemoteCommit.spec.incomingAdds)
      val outgoingAdds = cs.localCommit.spec.outgoingAdds ++ cs.remoteCommit.spec.incomingAdds ++ nextRemoteAdds

      for {
        preimage <- paymentPreimages
        add <- outgoingAdds
        if add.paymentHash == sha256(preimage)
      } yield (add, preimage)
    }

    def findTimedOutHtlc(tx: Transaction, hash160: ByteVector, htlcs: Seq[UpdateAddHtlc], extractPaymentHash: PartialFunction[ScriptWitness, ByteVector], timeoutTxs: Seq[Transaction] = Nil): Option[UpdateAddHtlc] = {
      val matchingTxs = timeoutTxs.filter(_.lockTime == tx.lockTime).filter(_.txIn.map(_.witness).collect(extractPaymentHash) contains hash160).sortBy(tx => tx.txOut.map(_.amount.toLong).sum -> tx.txid.toHex)
      val matchingHtlcs = htlcs.filter(add => add.cltvExpiry.underlying == tx.lockTime && ripemd160(add.paymentHash) == hash160).sortBy(add => add.amountMsat.toLong -> add.id)
      matchingHtlcs.zip(matchingTxs).collectFirst { case (add, timeoutTx) if timeoutTx.txid == tx.txid => add }
    }

    def timedoutHtlcs(cs: NormalCommits, localCommit: LocalCommit, localCommitPublished: LocalCommitPublished, tx: Transaction): (Set[UpdateAddHtlc], Boolean) = {
      def finder(hash: ByteVector): Option[UpdateAddHtlc] = findTimedOutHtlc(tx, hash, untrimmedHtlcs, Scripts.extractPaymentHashFromHtlcTimeout, localCommitPublished.htlcTimeoutTxs)

      lazy val untrimmedHtlcs = trimOfferedHtlcs(cs.localParams.dustLimit, localCommit.spec, cs.channelFeatures.commitmentFormat).map(_.add)

      // Fail dusty HTLCs if it's a commit tx, otherwise find the ones with matching hash
      if (tx.txid == localCommit.publishableTxs.commitTx.tx.txid) (localCommit.spec.outgoingAdds -- untrimmedHtlcs, true)
      else (tx.txIn.map(_.witness).collect(Scripts.extractPaymentHashFromHtlcTimeout).flatMap(finder).toSet, false)
    }

    def timedoutHtlcs(cs: NormalCommits, remoteCommit: RemoteCommit, remoteCommitPublished: RemoteCommitPublished, tx: Transaction): (Set[UpdateAddHtlc], Boolean) = {
      lazy val untrimmedHtlcs = trimReceivedHtlcs(cs.remoteParams.dustLimit, remoteCommit.spec, cs.channelFeatures.commitmentFormat).map(_.add)
      // HTLCs of one payment have the same hash and may have the same expiry, and not each of them has a tx of ours: an output which a tx takes is the only thing which tells them apart
      lazy val htlcByOutPoint = outgoingHtlcOutputs(cs, remoteCommitPublished.commitTx).map(_.swap).toMap

      // Fail dusty HTLCs if it's a commit tx, otherwise find the ones whose outputs are taken after a timeout
      if (tx.txid == remoteCommit.txid) (remoteCommit.spec.incomingAdds -- untrimmedHtlcs, true)
      else (tx.txIn.filter(txIn => Scripts.extractPaymentHashFromClaimHtlcTimeout isDefinedAt txIn.witness).flatMap(txIn => htlcByOutPoint get txIn.outPoint).toSet, false)
    }

    /**
     * If a commitment tx reaches min_depth, we need to fail the outgoing htlcs that will never reach the blockchain.
     * It could be because only us had signed them, or because a revoked commitment got confirmed.
     */
    def overriddenOutgoingHtlcs(d: DATA_CLOSING, tx: Transaction): Set[UpdateAddHtlc] = {
      val localCommit = d.commitments.localCommit
      val remoteCommit = d.commitments.remoteCommit
      val nextRemoteCommit_opt = d.commitments.remoteNextCommitInfo.left.toOption.map(_.nextRemoteCommit)
      if (localCommit.publishableTxs.commitTx.tx.txid == tx.txid) {
        // our commit got confirmed, so any htlc that is in their commitment but not in ours will never reach the chain
        val htlcsInRemoteCommit = remoteCommit.spec.htlcs ++ nextRemoteCommit_opt.map(_.spec.htlcs).getOrElse(Set.empty)
        // NB: from the POV of remote, their incoming htlcs are our outgoing htlcs
        htlcsInRemoteCommit.collect(incoming) -- localCommit.spec.outgoingAdds
      } else if (remoteCommit.txid == tx.txid) {
        // their commit got confirmed
        nextRemoteCommit_opt match {
          case Some(nextRemoteCommit) =>
            // we had signed a new commitment but they committed the previous one: an htlc which is in a new commitment only will never reach the chain
            // an htlc which they have failed after we had signed is not in our commitment, but it is in the one which got confirmed, so it is not overridden
            nextRemoteCommit.spec.incomingAdds -- remoteCommit.spec.incomingAdds
          case None =>
            // their last commitment got confirmed, so no htlcs will be overridden, they will timeout or be fulfilled on chain
            Set.empty
        }
      } else if (nextRemoteCommit_opt.map(_.txid).contains(tx.txid)) {
        // their last commitment got confirmed, so htlcs which it has will timeout or be fulfilled on chain
        // an htlc which is in their previous commitment only was settled by them while that commitment was not revoked: it will never reach the chain now
        remoteCommit.spec.incomingAdds -- nextRemoteCommit_opt.get.spec.incomingAdds
      } else if (d.revokedCommitPublished.map(_.commitTx.txid).contains(tx.txid)) {
        // a revoked commitment got confirmed: we will claim its outputs, but we also need to fail htlcs that are pending in the latest commitment:
        //  - outgoing htlcs that are in the local commitment but not in remote/nextRemote have already been fulfilled/failed so we don't care about them
        //  - outgoing htlcs that are in the remote/nextRemote commitment may not really be overridden, but since we are going to claim their output as a
        //    punishment we will never get the preimage and may as well consider them failed in the context of relaying htlcs
        remoteCommit.spec.incomingAdds ++ nextRemoteCommit_opt.toSeq.flatMap(_.spec.incomingAdds)
      } else {
        Set.empty
      }
    }

    /**
     * In CLOSING state, when we are notified that a transaction has been confirmed, we check if this tx belongs in the
     * local commit scenario and keep track of it.
     *
     * We need to keep track of all transactions spending the outputs of the commitment tx, because some outputs can be
     * spent both by us and our counterparty. Because of that, some of our transactions may never confirm and we don't
     * want to wait forever before declaring that the channel is CLOSED.
     */
    def updateLocalCommitPublished(localCommitPublished: LocalCommitPublished, at: TxConfirmedAt): LocalCommitPublished = {
      // even if our txes only have one input, maybe our counterparty uses a different scheme so we need to iterate
      // over all of them to check if they are relevant
      val relevantOutpoints = at.tx.txIn.map(_.outPoint).filter { outPoint =>
        // is this the commit tx itself ? (we could do this outside of the loop...)
        val isCommitTx = localCommitPublished.commitTx.txid == at.tx.txid
        // does the tx spend an output of the local commitment tx?
        val spendsTheCommitTx = localCommitPublished.commitTx.txid == outPoint.txid
        // is the tx one of our 3rd stage delayed txes? (a 3rd stage tx is a tx spending the output of an htlc tx, which
        // is itself spending the output of the commitment tx)
        val is3rdStageDelayedTx = localCommitPublished.claimHtlcDelayedTxs.map(_.txid).contains(at.tx.txid)
        isCommitTx || spendsTheCommitTx || is3rdStageDelayedTx
      }
      // then we add the relevant outpoints to the map keeping track of which txid spends which outpoint
      localCommitPublished.copy(irrevocablySpent = localCommitPublished.irrevocablySpent ++ relevantOutpoints.map(out => out -> at).toMap)
    }

    def updateRemoteCommitPublished(remoteCommitPublished: RemoteCommitPublished, at: TxConfirmedAt): RemoteCommitPublished = {
      // even if our txes only have one input, maybe our counterparty uses a different scheme so we need to iterate
      // over all of them to check if they are relevant
      val relevantOutpoints = at.tx.txIn.map(_.outPoint).filter { outPoint =>
        // is this the commit tx itself ? (we could do this outside of the loop...)
        val isCommitTx = remoteCommitPublished.commitTx.txid == at.tx.txid
        // does the tx spend an output of the remote commitment tx?
        val spendsTheCommitTx = remoteCommitPublished.commitTx.txid == outPoint.txid
        isCommitTx || spendsTheCommitTx
      }
      // then we add the relevant outpoints to the map keeping track of which txid spends which outpoint
      remoteCommitPublished.copy(irrevocablySpent = remoteCommitPublished.irrevocablySpent ++ relevantOutpoints.map(out => out -> at).toMap)
    }

    def updateRevokedCommitPublished(revokedCommitPublished: RevokedCommitPublished, at: TxConfirmedAt): RevokedCommitPublished = {
      // even if our txs only have one input, maybe our counterparty uses a different scheme so we need to iterate
      // over all of them to check if they are relevant
      val relevantOutpoints = at.tx.txIn.map(_.outPoint).filter { outPoint =>
        // is this the commit tx itself ? (we could do this outside of the loop...)
        val isCommitTx = revokedCommitPublished.commitTx.txid == at.tx.txid
        // does the tx spend an output of the remote commitment tx?
        val spendsTheCommitTx = revokedCommitPublished.commitTx.txid == outPoint.txid
        // is the tx one of our 3rd stage delayed txs? (a 3rd stage tx is a tx spending the output of an htlc tx, which
        // is itself spending the output of the commitment tx)
        val is3rdStageDelayedTx = revokedCommitPublished.claimHtlcDelayedPenaltyTxs.map(_.txid).contains(at.tx.txid)
        // does the tx spend an output of an htlc tx? (in which case it may invalidate one of our claim-htlc-delayed-penalty)
        val spendsHtlcOutput = revokedCommitPublished.claimHtlcDelayedPenaltyTxs.flatMap(_.txIn).map(_.outPoint).contains(outPoint)
        isCommitTx || spendsTheCommitTx || is3rdStageDelayedTx || spendsHtlcOutput
      }
      // then we add the relevant outpoints to the map keeping track of which txid spends which outpoint
      revokedCommitPublished.copy(irrevocablySpent = revokedCommitPublished.irrevocablySpent ++ relevantOutpoints.map(out => out -> at).toMap)
    }

    def isLocalCommitDone(localCommitPublished: LocalCommitPublished): Boolean = {
      def unconfirmedParents(tx: Transaction): Set[ByteVector32] = tx.txIn.map(_.outPoint.txid).toSet -- localCommitPublished.irrevocablySpent.values.map(_.tx.txid)

      val unconfirmedHtlcDelayedTxes = localCommitPublished.claimHtlcDelayedTxs.filter(tx => unconfirmedParents(tx).isEmpty).filterNot(localCommitPublished.isIrrevocablySpent)
      val ourNextStageTxs = localCommitPublished.claimMainDelayedOutputTx.toSeq ++ localCommitPublished.htlcSuccessTxs ++ localCommitPublished.htlcTimeoutTxs
      val commitOutputsSpendableByUs = ourNextStageTxs.flatMap(_.txIn).map(_.outPoint).toSet -- localCommitPublished.irrevocablySpent.keys
      localCommitPublished.isCommitConfirmed && commitOutputsSpendableByUs.isEmpty && unconfirmedHtlcDelayedTxes.isEmpty
    }

    def isRemoteCommitDone(remoteCommitPublished: RemoteCommitPublished): Boolean = {
      val ourNextStageTxs = remoteCommitPublished.claimMainOutputTx.toSeq ++ remoteCommitPublished.claimHtlcSuccessTxs ++ remoteCommitPublished.claimHtlcTimeoutTxs
      val commitOutputsSpendableByUs = ourNextStageTxs.flatMap(_.txIn).map(_.outPoint).toSet -- remoteCommitPublished.irrevocablySpent.keys
      remoteCommitPublished.isCommitConfirmed && commitOutputsSpendableByUs.isEmpty
    }

    // An output of our HTLC may have no tx of ours which takes it back, and a peer can still take it with a preimage
    // A channel is not done while such an output is there, until its payment is resolved and it is too late for anyone to take it within a protocol
    // An output of an HTLC which a peer has sent to us keeps a channel too, until someone takes it or until it is too late for a preimage to come
    def isRemoteCommitDone(cs: NormalCommits, remoteCommitPublished: RemoteCommitPublished, tip: Long): Boolean = isRemoteCommitDone(remoteCommitPublished) && {
      val abandoned = abandonedOutgoingHtlcs(cs, remoteCommitPublished, tip).toSet
      val openIncoming = incomingHtlcOutputs(cs, remoteCommitPublished.commitTx).filterNot { case (_, outPoint) => remoteCommitPublished.irrevocablySpent contains outPoint }
      val isOutgoingDone = unclaimedOutgoingHtlcs(cs, remoteCommitPublished).forall { case pair @ (add, _) => cs.postCloseOutgoingResolvedIds.contains(add.id) && abandoned.contains(pair) }
      isOutgoingDone && isTooLateToFulfill(openIncoming.map(_._1), tip)
    }

    // Our commit tx may have an output of an HTLC whose preimage is not known yet: no tx of ours takes it then, but a channel is not done while it can still be taken with a preimage
    def isLocalCommitDone(cs: NormalCommits, localCommitPublished: LocalCommitPublished, tip: Long): Boolean = isLocalCommitDone(localCommitPublished) && {
      val openIncoming = incomingHtlcOutputs(cs.localCommit).filterNot { case (_, outPoint) => localCommitPublished.irrevocablySpent contains outPoint }
      isTooLateToFulfill(openIncoming.map(_._1), tip)
    }

    def isRevokedCommitDone(revokedCommitPublished: RevokedCommitPublished): Boolean = {
      // If one of the tx inputs has been spent, the tx has already been confirmed or a competing tx has been confirmed
      def alreadySpent(tx: Transaction): Boolean = tx.txIn.exists(input => revokedCommitPublished.irrevocablySpent contains input.outPoint)

      def unconfirmedParents(tx: Transaction): Set[ByteVector32] = tx.txIn.map(_.outPoint.txid).toSet -- revokedCommitPublished.irrevocablySpent.values.map(_.tx.txid)

      val unconfirmedHtlcDelayedTxs = revokedCommitPublished.claimHtlcDelayedPenaltyTxs.filter(tx => unconfirmedParents(tx).isEmpty).filterNot(alreadySpent)
      val ourNextStageTxs = revokedCommitPublished.claimMainOutputTx.toSeq ++ revokedCommitPublished.mainPenaltyTx ++ revokedCommitPublished.htlcPenaltyTxs
      val commitOutputsSpendableByUs = ourNextStageTxs.flatMap(_.txIn).map(_.outPoint).toSet -- revokedCommitPublished.irrevocablySpent.keys
      revokedCommitPublished.isCommitConfirmed && commitOutputsSpendableByUs.isEmpty && unconfirmedHtlcDelayedTxs.isEmpty
    }
  }

  def chainFeePaid(tx: Transaction, data: DATA_CLOSING): Option[Satoshi] = {
    val isCommitTx = tx.txIn.map(_.outPoint).contains(data.commitments.commitInput.outPoint)
    val isFeeDefineable = tx.txIn.size == 1 && (data.commitments.localParams.isFunder || !isCommitTx)
    // Only the funder pays the commit tx fee, but 2nd-stage and 3rd-stage tx fees are paid by their recipients
    // we can compute the fees only for transactions with a single parent for which we know the output amount

    if (isFeeDefineable) {
      val outPoint = tx.txIn.head.outPoint
      val chanTxMap = (data.balanceRefunds ++ data.paymentLeftoverRefunds).map(channelTx => channelTx.txid -> channelTx).toMap
      // A tx of a peer which takes an output of a commit tx is seen here too, its fee is not ours
      // A tx of ours may be unknown: it was made at another feerate before a wallet was restored, so it is also known by where it pays
      val isOurs = isCommitTx || chanTxMap.contains(tx.txid) || tx.txOut.forall(_.publicKeyScript == data.commitments.localParams.defaultFinalScriptPubKey)
      val parent = if (isCommitTx) Some(data.commitments.commitInput.txOut) else chanTxMap.get(outPoint.txid).filter(_ => isOurs).map(_ txOut outPoint.index.toInt)
      parent.map(_.amount - tx.txOut.map(_.amount).sum)
    } else None
  }
}
