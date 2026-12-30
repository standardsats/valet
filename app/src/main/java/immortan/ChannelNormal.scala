package immortan

import com.softwaremill.quicklens._
import fr.acinq.bitcoin.Crypto.PrivateKey
import fr.acinq.bitcoin.{ByteVector32, Crypto, OutPoint, Transaction}
import fr.acinq.eclair._
import fr.acinq.eclair.blockchain._
import fr.acinq.eclair.blockchain.electrum.ElectrumClient
import fr.acinq.eclair.blockchain.electrum.ElectrumWallet.GenerateTxResponse
import fr.acinq.eclair.blockchain.fee.FeeratePerKw
import fr.acinq.eclair.channel.Helpers.Closing
import fr.acinq.eclair.channel._
import fr.acinq.eclair.crypto.ShaChain
import fr.acinq.eclair.payment.OutgoingPaymentPacket
import fr.acinq.eclair.transactions.Transactions.TxOwner
import fr.acinq.eclair.transactions._
import fr.acinq.eclair.wire._
import immortan.Channel._
import immortan.crypto.Tools._
import immortan.sqlite.ChannelTxFeesTable
import immortan.utils.Rx
import scodec.bits.ByteVector

import scala.collection.immutable.Queue
import scala.concurrent.duration._
import scala.util.Try


object ChannelNormal {
  // Deterministic SCID alias derived from channelId. Constrained to 48 bits so the value
  // is unambiguously non-negative when interpreted as a signed Long and stays well within
  // the unsigned uint64 range expected by peers tracking aliases as UInt64.
  def stableAlias(channelId: ByteVector32): Long =
    channelId.bytes.take(8).toArray.foldLeft(0L)((acc, b) => (acc << 8) | (b & 0xff)) & 0x0000ffffffffffffL

  // HTLC infos of a channel are stored under this id and are removed by it once a channel is closed
  // It is made of a secret of a channel, so a peer can neither choose nor guess it: one channel can not remove HTLC infos of another channel
  // Stored infos are removed by this id only, so a way it is made stays the same in versions to come
  def htlcInfoId(cs: NormalCommits): Long = Crypto.sha256(cs.localParams.keys.shaSeed.bytes ++ cs.channelId.bytes).bytes.take(8).toLong()

  def make(initListeners: Set[ChannelListener], normalData: HasNormalCommitments, bag: ChannelBag): ChannelNormal = new ChannelNormal(bag) {
    def SEND(messages: LightningMessage*): Unit = CommsTower.sendMany(messages, normalData.commitments.remoteInfo.nodeSpecificPair)
    def STORE(normalData1: PersistentChannelData): PersistentChannelData = bag.put(normalData1)
    listeners = initListeners
    doProcess(normalData)
  }
}

abstract class ChannelNormal(bag: ChannelBag) extends Channel {
  def watchConfirmedSpent(cs: NormalCommits, watchConfirmed: Boolean, watchSpent: Boolean): Unit = {
    if (watchConfirmed) LNParams.chainWallets.watcher ! WatchConfirmed(receiver, cs.commitInput.outPoint.txid, cs.commitInput.txOut.publicKeyScript, LNParams.minDepthBlocks, BITCOIN_FUNDING_DEPTHOK)
    if (watchSpent) LNParams.chainWallets.watcher ! WatchSpent(receiver, cs.commitInput.outPoint.txid, cs.commitInput.outPoint.index.toInt, cs.commitInput.txOut.publicKeyScript, cs.commitInput.txOut.amount, BITCOIN_FUNDING_SPENT)
  }

  def watchCancelled(cancelTx: Transaction): Unit =
    LNParams.chainWallets.watcher ! WatchConfirmed(receiver, cancelTx, BITCOIN_TX_CONFIRMED(cancelTx), minDepth = LNParams.minDepthBlocks)

  def doProcess(change: Any): Unit =
    Tuple3(data, change, state) match {

      // OPENING PHASE: FUNDER FLOW

      case (null, init: INPUT_INIT_FUNDER, -1) =>
        val ChannelKeys(_, _, fundingKey, revocationKey, _, delayedPaymentKey, htlcKey) = init.localParams.keys
        val tlvRecords = Seq[OpenChannelTlv](ChannelTlv.UpfrontShutdownScript(ByteVector.empty)) ++
          init.channelFeatures.channelType_opt.map(ChannelTlv.ChannelTypeTlv).toSeq
        val openTlvStream: TlvStream[OpenChannelTlv] = TlvStream(tlvRecords: _*)

        val open = OpenChannel(LNParams.chainHash, init.temporaryChannelId, init.fundingAmount, init.pushAmount, init.localParams.dustLimit, init.localParams.maxHtlcValueInFlightMsat,
          init.localParams.channelReserve, init.localParams.htlcMinimum, init.initialFeeratePerKw, init.localParams.toSelfDelay, init.localParams.maxAcceptedHtlcs, fundingKey.publicKey,
          revocationBasepoint = revocationKey.publicKey, paymentBasepoint = init.localParams.walletStaticPaymentBasepoint, delayedPaymentBasepoint = delayedPaymentKey.publicKey,
          htlcBasepoint = htlcKey.publicKey, init.localParams.keys.commitmentPoint(index = 0L), init.channelFlags, openTlvStream)

        val data1 = DATA_WAIT_FOR_ACCEPT_CHANNEL(init, open)
        BECOME(data1, WAIT_FOR_ACCEPT)
        SEND(open)


      case (wait: DATA_WAIT_FOR_ACCEPT_CHANNEL, accept: AcceptChannel, WAIT_FOR_ACCEPT) =>
        val data1 = DATA_WAIT_FOR_FUNDING_INTERNAL(wait.initFunder, RemoteParams(accept.dustLimitSatoshis, accept.maxHtlcValueInFlightMsat,
          accept.channelReserveSatoshis, accept.htlcMinimumMsat, accept.toSelfDelay, accept.maxAcceptedHtlcs, accept.fundingPubkey,
          accept.revocationBasepoint, accept.paymentBasepoint, accept.delayedPaymentBasepoint, accept.htlcBasepoint),
          accept.firstPerCommitmentPoint, wait.lastSent)

        Helpers.validateParamsFunder(data1.lastSent, accept)
        BECOME(data1, WAIT_FOR_ACCEPT)


      case (wait: DATA_WAIT_FOR_FUNDING_INTERNAL, realFunding: GenerateTxResponse, WAIT_FOR_ACCEPT) =>
        val fundingOutputIndex = realFunding.tx.txOut.indexWhere(_.publicKeyScript == realFunding.pubKeyScriptToAmount.keys.head)

        val (localSpec, localCommitTx, remoteSpec, remoteCommitTx) =
          Helpers.Funding.makeFirstCommitTxs(wait.initFunder.channelFeatures, wait.initFunder.localParams, wait.remoteParams,
            realFunding.pubKeyScriptToAmount.values.head, wait.initFunder.pushAmount, wait.initFunder.initialFeeratePerKw,
            realFunding.tx.hash, fundingOutputIndex, wait.remoteFirstPerCommitmentPoint)

        require(fundingOutputIndex >= 0, "Funding input is missing")
        require(realFunding.pubKeyScriptToAmount.values.head == localCommitTx.input.txOut.amount, "Commit and funding tx amounts differ")
        require(realFunding.pubKeyScriptToAmount.keys.head == localCommitTx.input.txOut.publicKeyScript, "Commit and funding tx scripts differ")
        require(realFunding.pubKeyScriptToAmount.size == 1, "Funding spends to multiple destinations, should only be channel one")

        val localSigOfRemoteTx = Transactions.sign(remoteCommitTx, wait.initFunder.localParams.keys.fundingKey.privateKey, TxOwner.Remote, wait.initFunder.channelFeatures.commitmentFormat)
        val fundingCreated = FundingCreated(wait.initFunder.temporaryChannelId, realFunding.tx.hash, fundingOutputIndex, localSigOfRemoteTx)
        val remoteCommit = RemoteCommit(index = 0L, remoteSpec, remoteCommitTx.tx.txid, wait.remoteFirstPerCommitmentPoint)

        val data1 = DATA_WAIT_FOR_FUNDING_SIGNED(wait.initFunder.remoteInfo, channelId = toLongId(realFunding.tx.hash, fundingOutputIndex),
          wait.initFunder.localParams, wait.remoteParams, realFunding.tx, realFunding.fee, localSpec, localCommitTx, remoteCommit,
          wait.lastSent.channelFlags, wait.initFunder.channelFeatures, fundingCreated)

        BECOME(data1, WAIT_FOR_ACCEPT)
        SEND(fundingCreated)


      case (wait: DATA_WAIT_FOR_FUNDING_SIGNED, signed: FundingSigned, WAIT_FOR_ACCEPT) =>
        val localSigOfLocalTx = Transactions.sign(wait.localCommitTx, wait.localParams.keys.fundingKey.privateKey, TxOwner.Local, wait.channelFeatures.commitmentFormat)
        val signedLocalCommitTx = Transactions.addSigs(wait.localCommitTx, wait.localParams.keys.fundingKey.publicKey, wait.remoteParams.fundingPubKey, localSigOfLocalTx, signed.signature)

        // Make sure their supplied signature is correct before committing
        require(Transactions.checkSpendable(signedLocalCommitTx).isSuccess)

        val publishableTxs = PublishableTxs(signedLocalCommitTx, Nil)
        val commits = NormalCommits(wait.channelFlags, wait.channelId, wait.channelFeatures, Right(randomKey.publicKey), ShaChain.init, updateOpt = None,
          postCloseOutgoingResolvedIds = Set.empty, wait.remoteInfo, wait.localParams, wait.remoteParams, LocalCommit(index = 0L, wait.localSpec, publishableTxs),
          wait.remoteCommit, LocalChanges(Nil, Nil, Nil), RemoteChanges(Nil, Nil, Nil), localNextHtlcId = 0L, remoteNextHtlcId = 0L, signedLocalCommitTx.input)

        watchConfirmedSpent(commits, watchConfirmed = true, watchSpent = true)
        // Persist a channel unconditionally, try to re-publish a funding tx on restart unconditionally (don't react to commit=false, we can't trust remote servers on this)
        StoreBecomeSend(DATA_WAIT_FOR_FUNDING_CONFIRMED(commits, wait.fundingTx.asSome, System.currentTimeMillis, Left(wait.lastSent), deferred = None), WAIT_FUNDING_DONE)

      // OPENING PHASE: FUNDEE FLOW

      case (null, init: INPUT_INIT_FUNDEE, -1) =>
        // A channel of a type which we do not take is declined right away, before anything is accepted
        // A peer is told why: it gets no reply to its offer otherwise, and waits for one
        for (reason <- Try(Helpers.validateChannelType(init.theirOpen.temporaryChannelId, init.theirOpen.channelType_opt, init.channelFeatures)).failed) {
          SEND(Fail(init.theirOpen.temporaryChannelId, "A declined peer offered unsafe channel type"))
          throw reason
        }

        val ChannelKeys(_, _, fundingKey, revocationKey, _, delayedPaymentKey, htlcKey) = init.localParams.keys
        // Echo back the funder's channel type (BOLT 2: fundee MUST set channel_type to the same value
        // as in open_channel, so the funder's validateParamsFunder check doesn't reject our accept_channel).
        val acceptTlvRecords = Seq[AcceptChannelTlv](ChannelTlv.UpfrontShutdownScript(ByteVector.empty)) ++
          init.channelFeatures.channelType_opt.map(ChannelTlv.ChannelTypeTlv).toSeq
        val acceptTlvStream: TlvStream[AcceptChannelTlv] = TlvStream(acceptTlvRecords: _*)

        val accept = AcceptChannel(init.theirOpen.temporaryChannelId, init.localParams.dustLimit, init.localParams.maxHtlcValueInFlightMsat, init.localParams.channelReserve,
          init.localParams.htlcMinimum, minimumDepth = LNParams.minDepthBlocks, init.localParams.toSelfDelay, init.localParams.maxAcceptedHtlcs, fundingPubkey = fundingKey.publicKey,
          revocationBasepoint = revocationKey.publicKey, paymentBasepoint = init.localParams.walletStaticPaymentBasepoint, delayedPaymentBasepoint = delayedPaymentKey.publicKey,
          htlcBasepoint = htlcKey.publicKey, init.localParams.keys.commitmentPoint(index = 0L), acceptTlvStream)

        val data1 = DATA_WAIT_FOR_FUNDING_CREATED(init, RemoteParams(init.theirOpen.dustLimitSatoshis, init.theirOpen.maxHtlcValueInFlightMsat, init.theirOpen.channelReserveSatoshis,
          init.theirOpen.htlcMinimumMsat, init.theirOpen.toSelfDelay, init.theirOpen.maxAcceptedHtlcs, init.theirOpen.fundingPubkey, init.theirOpen.revocationBasepoint,
          init.theirOpen.paymentBasepoint, init.theirOpen.delayedPaymentBasepoint, init.theirOpen.htlcBasepoint), accept)

        BECOME(data1, WAIT_FOR_ACCEPT)
        SEND(accept)


      case (wait: DATA_WAIT_FOR_FUNDING_CREATED, created: FundingCreated, WAIT_FOR_ACCEPT) =>
        val (localSpec, localCommitTx, remoteSpec, remoteCommitTx) = Helpers.Funding.makeFirstCommitTxs(wait.initFundee.channelFeatures, wait.initFundee.localParams,
          wait.remoteParams, wait.initFundee.theirOpen.fundingSatoshis, wait.initFundee.theirOpen.pushMsat, wait.initFundee.theirOpen.feeratePerKw, created.fundingTxid,
          created.fundingOutputIndex, wait.initFundee.theirOpen.firstPerCommitmentPoint)

        val localSigOfLocalTx = Transactions.sign(localCommitTx, wait.initFundee.localParams.keys.fundingKey.privateKey, TxOwner.Local, wait.initFundee.channelFeatures.commitmentFormat)
        val signedLocalCommitTx = Transactions.addSigs(localCommitTx, wait.initFundee.localParams.keys.fundingKey.publicKey, wait.remoteParams.fundingPubKey, localSigOfLocalTx, created.signature)
        val localSigOfRemoteTx = Transactions.sign(remoteCommitTx, wait.initFundee.localParams.keys.fundingKey.privateKey, TxOwner.Remote, wait.initFundee.channelFeatures.commitmentFormat)
        val fundingSigned = FundingSigned(channelId = toLongId(created.fundingTxid, created.fundingOutputIndex), signature = localSigOfRemoteTx)

        val publishableTxs = PublishableTxs(signedLocalCommitTx, Nil)
        val commits = NormalCommits(wait.initFundee.theirOpen.channelFlags, fundingSigned.channelId, wait.initFundee.channelFeatures, Right(randomKey.publicKey), ShaChain.init, updateOpt = None,
          postCloseOutgoingResolvedIds = Set.empty[Long], wait.initFundee.remoteInfo, wait.initFundee.localParams, wait.remoteParams, LocalCommit(index = 0L, localSpec, publishableTxs),
          RemoteCommit(index = 0L, remoteSpec, remoteCommitTx.tx.txid, remotePerCommitmentPoint = wait.initFundee.theirOpen.firstPerCommitmentPoint), LocalChanges(Nil, Nil, Nil),
          RemoteChanges(Nil, Nil, Nil), localNextHtlcId = 0L, remoteNextHtlcId = 0L, signedLocalCommitTx.input)

        require(Transactions.checkSpendable(signedLocalCommitTx).isSuccess)
        Helpers.validateParamsFundee(wait.initFundee.theirOpen, commits)

        val data1 = DATA_WAIT_FOR_FUNDING_CONFIRMED(commits, None, System.currentTimeMillis, fundingSigned.asRight)
        watchConfirmedSpent(commits, watchConfirmed = true, watchSpent = true)
        StoreBecomeSend(data1, WAIT_FUNDING_DONE, fundingSigned)

      // AWAITING CONFIRMATION

      case (wait: DATA_WAIT_FOR_FUNDING_CONFIRMED, CMD_CANCEL_FUNDING(cancelTx), SLEEPING | WAIT_FUNDING_DONE) if !wait.cancelTxs.contains(cancelTx) =>
        // This is stored before anyone gets that tx: a channel would send its funding tx again otherwise, and would wait for it forever
        StoreBecomeSend(wait.copy(cancelTxs = wait.cancelTxs :+ cancelTx), state)
        watchCancelled(cancelTx)


      case (wait: DATA_WAIT_FOR_FUNDING_CONFIRMED, CMD_KEEP_FUNDING(cancelTx), SLEEPING | WAIT_FUNDING_DONE) if wait.cancelTxs.contains(cancelTx) =>
        // A watch stays: a server may have refused a tx and kept it
        StoreBecomeSend(wait.copy(cancelTxs = wait.cancelTxs diff List(cancelTx)), state)


      case (wait: DATA_WAIT_FOR_FUNDING_CONFIRMED, WatchEventConfirmed(BITCOIN_TX_CONFIRMED(cancelTx), _, _), SLEEPING | WAIT_FUNDING_DONE) =>
        LNParams.logBag.put("channel-funding-cancelled", s"${wait.commitments.commitInput.outPoint.txid} by ${cancelTx.txid} in state=$state")
        // There is nothing to get back from this channel: its funding tx can not be confirmed, so a wallet has all the coins
        BECOME(wait.copy(cancelTxs = (wait.cancelTxs :+ cancelTx).distinct), CLOSING)
        removeFromDb(wait)


      case (wait: DATA_WAIT_FOR_FUNDING_CONFIRMED, event: WatchEventConfirmed, SLEEPING | WAIT_FUNDING_DONE) =>
        LNParams.logBag.put("channel-funding-confirmed", s"${event.txConfirmedAt.tx.txid} at height=${event.txConfirmedAt.blockHeight} in state=$state")
        if (Try(wait checkSpend event.txConfirmedAt.tx).isFailure) StoreBecomeSend(DATA_CLOSING(wait.commitments, System.currentTimeMillis), CLOSING) else {
          // Derive a stable alias from channelId first 8 bytes (option_scid_alias: we MUST include alias TLV)
          val ourAlias = ChannelNormal.stableAlias(wait.channelId)
          val aliasTlv = TlvStream[FundingLockedTlv](FundingLockedTlv.ShortChannelIdAlias(ourAlias))
          val channelId = wait.channelId;
          val nextPerCommitmentPoint = wait.commitments.localParams.keys.commitmentPoint(1L);
          val fundingLocked = FundingLocked(channelId, nextPerCommitmentPoint, aliasTlv)
          val shortChannelId = ShortChannelId(event.txConfirmedAt.blockHeight, event.txIndex, wait.commitments.commitInput.outPoint.index.toInt)
          StoreBecomeSend(DATA_WAIT_FOR_FUNDING_LOCKED(wait.commitments, shortChannelId, fundingLocked), state, fundingLocked)
          wait.deferred.foreach(process)
        }


      case (wait: DATA_WAIT_FOR_FUNDING_CONFIRMED, locked: FundingLocked, WAIT_FUNDING_DONE) =>
        // No need to store their message, they will re-send if we get disconnected
        BECOME(wait.copy(deferred = locked.asSome), WAIT_FUNDING_DONE)


      case (wait: DATA_WAIT_FOR_FUNDING_LOCKED, locked: FundingLocked, WAIT_FUNDING_DONE) =>
        val aliasParams = locked.alias.map(RemoteAlias.apply).toList
        val commits1 = wait.commitments.copy(remoteNextCommitInfo = locked.nextPerCommitmentPoint.asRight,
          extParams = wait.commitments.extParams ++ aliasParams)
        StoreBecomeSend(DATA_NORMAL(commits1, wait.shortChannelId), OPEN)


      // LND sends its channel_update right after Init on each connection, so it can arrive before its channel_ready
      case (wait: DATA_WAIT_FOR_FUNDING_LOCKED, update: ChannelUpdate, SLEEPING | WAIT_FUNDING_DONE)
        if wait.commitments.updateOpt.forall(_.core != update.core) &&
          (update.shortChannelId == wait.shortChannelId || update.shortChannelId == ChannelNormal.stableAlias(wait.channelId)) =>
        StoreBecomeSend(wait withNewCommits wait.commitments.copy(updateOpt = update.asSome), state)

      // MAIN LOOP

      case (some: HasNormalCommitments, WatchEventSpent(BITCOIN_FUNDING_SPENT, tx), OPEN | SLEEPING | CLOSING | WAIT_FUNDING_DONE) =>
        // Catch all possible closings in one go, account for us receiving various closing txs multiple times

        some match {
          case closing: DATA_CLOSING if closing.mutualClosePublished.exists(_.txid == tx.txid) =>
          case closing: DATA_CLOSING if closing.localCommitPublished.exists(_.commitTx.txid == tx.txid) =>
          case closing: DATA_CLOSING if closing.remoteCommitPublished.exists(_.commitTx.txid == tx.txid) =>
          case closing: DATA_CLOSING if closing.nextRemoteCommitPublished.exists(_.commitTx.txid == tx.txid) =>
          case closing: DATA_CLOSING if closing.futureRemoteCommitPublished.exists(_.commitTx.txid == tx.txid) =>
          case closing: DATA_CLOSING if closing.mutualCloseProposed.exists(_.txid == tx.txid) => handleMutualClose(tx, closing)
          case negs: DATA_NEGOTIATING if negs.bestUnpublishedClosingTxOpt.exists(_.txid == tx.txid) => handleMutualClose(tx, negs)
          case negs: DATA_NEGOTIATING if negs.closingTxProposed.flatten.exists(_.unsignedTx.txid == tx.txid) => handleMutualClose(tx, negs)
          case waitPublishFuture: DATA_WAIT_FOR_REMOTE_PUBLISH_FUTURE_COMMITMENT => handleRemoteSpentFuture(tx, waitPublishFuture.commitments)
          case _ if some.commitments.remoteNextCommitInfo.left.exists(_.nextRemoteCommit.txid == tx.txid) => handleRemoteSpentNext(tx, some)
          case _ if tx.txid == some.commitments.remoteCommit.txid => handleRemoteSpentCurrent(tx, some)
          case _ => handleRemoteSpentOther(tx, some)
        }


      case (norm: DATA_NORMAL, CurrentBlockCount(tip), OPEN | SLEEPING) =>
        val sentExpiredRouted = norm.commitments.allOutgoing.exists(add => tip > add.cltvExpiry.underlying && add.fullTag.tag == PaymentTagTlv.TRAMPLOINE_ROUTED)
        val threshold = Transactions.receivedHtlcTrimThreshold(norm.commitments.remoteParams.dustLimit, norm.commitments.remoteCommit.spec, norm.commitments.channelFeatures.commitmentFormat)
        val largeReceivedRevealed = norm.commitments.revealedFulfills.filter(_.theirAdd.amountMsat > threshold * LNParams.minForceClosableIncomingHtlcAmountToFeeRatio)
        val expiredReceivedRevealed = largeReceivedRevealed.exists(localFulfill => tip > localFulfill.theirAdd.cltvExpiry.underlying - LNParams.ncFulfillSafetyBlocks)
        if (sentExpiredRouted || expiredReceivedRevealed) throw ExpiredHtlcInNormalChannel(norm.channelId, sentExpiredRouted, expiredReceivedRevealed)


      case (some: HasNormalCommitments, remoteInfo: RemoteNodeInfo, _) if some.commitments.remoteInfo.nodeId == remoteInfo.nodeId =>
        StoreBecomeSend(some withNewCommits some.commitments.copy(remoteInfo = remoteInfo.safeAlias), state)


      case (norm: DATA_NORMAL, update: ChannelUpdate, OPEN | SLEEPING)
        if norm.commitments.updateOpt.forall(_.core != update.core) &&
          (update.shortChannelId == norm.shortChannelId ||
            update.shortChannelId == ChannelNormal.stableAlias(norm.commitments.channelId) ||
            norm.commitments.remoteAlias.contains(update.shortChannelId)) =>
        // ChannelMaster.onMessage broadcasts every ChannelUpdate to all channels with the same peer, so we
        // must filter by SCID to avoid one channel's update clobbering updateOpt on a sibling channel.
        // Accept any of: the real on-chain SCID, the alias we sent in our channel_ready (peers send updates
        // referring to a channel by the alias we asked them to use), or the remote's alias.
        StoreBecomeSend(norm withNewCommits norm.commitments.copy(updateOpt = update.asSome), state)


      case (norm: DATA_NORMAL, locked: FundingLocked, OPEN | SLEEPING) if locked.alias.isDefined && norm.commitments.remoteAlias.isEmpty =>
        // Peer sent channel_ready with alias TLV (option_scid_alias). Store it so routing hints use the alias SCID,
        // which is what the peer's ChannelRelayer accepts for incoming HTLC forwarding.
        val commits1 = norm.commitments.copy(extParams = norm.commitments.extParams :+ RemoteAlias(locked.alias.get))
        StoreBecomeSend(norm withNewCommits commits1, state)


      // It is assumed that LNParams.feeRates.info is updated at this point
      case (norm: DATA_NORMAL, CMD_CHECK_FEERATE, OPEN) if norm.commitments.localParams.isFunder =>
        nextFeerate(norm, LNParams.shouldSendUpdateFeerateDiff).map(norm.commitments.sendFee).toList match {
          case (commits1, balanceAfterFeeUpdate, ourRatesUpdateMsg) :: Nil if balanceAfterFeeUpdate.toLong >= 0L =>
            // Technically we still require feerate update at this point since local commit feerate is not refreshed yet
            // but we may start sending new HTLCs right away because remote peer will see them AFTER update signature
            StoreBecomeSend(norm.copy(commitments = commits1, feeUpdateRequired = false), OPEN, ourRatesUpdateMsg)
            doProcess(CMD_SIGN)

          case (_, balanceAfterFeeUpdate, _) :: Nil if balanceAfterFeeUpdate.toLong < 0L =>
            // We need a feerate update but can't afford it right now so wait and reject outgoing adds
            // situation is expected to normalize by either sending it later or getting better feerates
            StoreBecomeSend(norm.copy(feeUpdateRequired = true), OPEN)

          case Nil if norm.feeUpdateRequired =>
            // We don't need a feerate update, but persisted state indicates it was required
            // we have probably gotten another feerates which are more in line with current ones
            StoreBecomeSend(norm.copy(feeUpdateRequired = false), OPEN)

          case Nil =>
            // Do nothing
        }


      case (negs: DATA_NEGOTIATING, _: CMD_CLOSE, _) if negs.bestUnpublishedClosingTxOpt.nonEmpty => handleMutualClose(negs.bestUnpublishedClosingTxOpt.get, negs)
      case (some: HasNormalCommitments, cmd: CMD_CLOSE, OPEN | SLEEPING | WAIT_FUNDING_DONE | CLOSING) if cmd.force => spendLocalCurrent(some, cmd)


      // We may schedule shutdown while channel is offline
      case (norm: DATA_NORMAL, cmd: CMD_CLOSE, OPEN | SLEEPING) =>
        val localScriptPubKey = cmd.scriptPubKey.getOrElse(norm.commitments.localParams.defaultFinalScriptPubKey)
        val isValidFinalScriptPubkey = Closing.isValidFinalScriptPubkey(localScriptPubKey)
        // It's important that local Shutdown MUST be persisted if sent to remote peer
        // it will be resent on restart and won't be resent on entering negotiations
        val shutdown = Shutdown(norm.channelId, localScriptPubKey)

        if (!isValidFinalScriptPubkey) throw CMDException(CMD_CLOSE.INVALID_CLOSING_PUBKEY, cmd)
        else if (norm.localShutdown.isDefined) throw CMDException(CMD_CLOSE.ALREADY_IN_PROGRESS, cmd)
        else if (norm.commitments.localHasUnsignedOutgoingHtlcs) throw CMDException(CMD_CLOSE.CHANNEL_BUSY, cmd)
        else StoreBecomeSend(norm.copy(localShutdown = shutdown.asSome), state, shutdown)


      case (norm: DATA_NORMAL, cmd: CMD_ADD_HTLC, OPEN | SLEEPING) =>
        norm.commitments.sendAdd(cmd, blockHeight = LNParams.blockCount.get) match {
          case _ if norm.localShutdown.nonEmpty || norm.remoteShutdown.nonEmpty =>
            events addRejectedLocally ChannelNotAbleToSend(cmd.incompleteAdd)

          case _ if SLEEPING == state =>
            // Tell outgoing FSM to not exclude this channel yet
            events addRejectedLocally ChannelOffline(cmd.incompleteAdd)

          case _ if norm.commitments.localParams.isFunder && norm.feeUpdateRequired =>
            // It's dangerous to send payments when we need a feerate update but can not afford it
            events addRejectedLocally ChannelNotAbleToSend(cmd.incompleteAdd)

          case _ if !norm.commitments.localParams.isFunder && cmd.fullTag.tag == PaymentTagTlv.TRAMPLOINE_ROUTED && nextFeerate(norm, LNParams.shouldRejectPaymentFeerateDiff).isDefined =>
            // It's dangerous to send routed payments as a fundee when we need a feerate update but peer has not sent us one yet
            events addRejectedLocally ChannelNotAbleToSend(cmd.incompleteAdd)

          case Left(reason) =>
            events addRejectedLocally reason

          case Right(commits1 ~ updateAddHtlcMsg) =>
            BECOME(norm.copy(commitments = commits1), OPEN)
            SEND(msg = updateAddHtlcMsg)
            process(CMD_SIGN)
        }


      case (_, cmd: CMD_ADD_HTLC, _) =>
        // Instruct upstream to skip this channel in such a state
        val reason = ChannelNotAbleToSend(cmd.incompleteAdd)
        events addRejectedLocally reason


      case (norm: DATA_NORMAL, cmd: CMD_FULFILL_HTLC, OPEN | SLEEPING)
        // CMD_SIGN will be sent from ChannelMaster strictly after outgoing FSM sends this command
        if norm.commitments.latestReducedRemoteSpec.findOutgoingHtlcById(cmd.theirAdd.id).isDefined =>
        val (commits1, ourFulfillMsg) = norm.commitments.sendFulfill(cmd)
        // A peer gets a preimage here and may disconnect instead of signing, so our fulfill is stored first and is kept until it is signed
        // A preimage may also be revealed elsewhere while this channel is offline: our fulfill is stored then too, and is sent on reconnect
        if (SLEEPING == state) StoreBecomeSend(norm.copy(commitments = commits1), SLEEPING)
        else StoreBecomeSend(norm.copy(commitments = commits1), OPEN, ourFulfillMsg)


      case (norm: DATA_NORMAL, cmd: CMD_FAIL_HTLC, OPEN)
        // CMD_SIGN will be sent from ChannelMaster strictly after outgoing FSM sends this command
        if norm.commitments.latestReducedRemoteSpec.findOutgoingHtlcById(cmd.theirAdd.id).isDefined =>
        val msg = OutgoingPaymentPacket.buildHtlcFailure(cmd, theirAdd = cmd.theirAdd)
        val commits1 = norm.commitments.addLocalProposal(msg)
        BECOME(norm.copy(commitments = commits1), OPEN)
        SEND(msg)


      case (norm: DATA_NORMAL, cmd: CMD_FAIL_MALFORMED_HTLC, OPEN)
        // CMD_SIGN will be sent from ChannelMaster strictly after outgoing FSM sends this command
        if norm.commitments.latestReducedRemoteSpec.findOutgoingHtlcById(cmd.theirAdd.id).isDefined =>
        val msg = UpdateFailMalformedHtlc(norm.channelId, cmd.theirAdd.id, cmd.onionHash, cmd.failureCode)
        val commits1 = norm.commitments.addLocalProposal(msg)
        BECOME(norm.copy(commitments = commits1), OPEN)
        SEND(msg)


      case (norm: DATA_NORMAL, CMD_SIGN, OPEN) if norm.commitments.localHasChanges && norm.commitments.remoteNextCommitInfo.isRight =>
        // We have something to sign and remote unused pubKey, don't forget to store revoked HTLC data

        val (commits1, commitSigMessage, nextRemoteCommit) = norm.commitments.sendCommit
        val out = Transactions.trimOfferedHtlcs(norm.commitments.remoteParams.dustLimit, nextRemoteCommit.spec, norm.commitments.channelFeatures.commitmentFormat)
        val in = Transactions.trimReceivedHtlcs(norm.commitments.remoteParams.dustLimit, nextRemoteCommit.spec, norm.commitments.channelFeatures.commitmentFormat)
        // This is stored before our signature is sent: a peer has a new commit tx once it gets our signature, and its HTLC outputs can not be punished without this data
        bag.putHtlcInfos(out ++ in, ChannelNormal.htlcInfoId(norm.commitments), nextRemoteCommit.index)
        StoreBecomeSend(norm.copy(commitments = commits1), OPEN, commitSigMessage)


      case (norm: DATA_NORMAL, CMD_SIGN, OPEN) if norm.remoteShutdown.isDefined && !norm.commitments.localHasUnsignedOutgoingHtlcs =>
        // We have nothing to sign left AND no unsigned outgoing HTLCs AND remote peer wishes to close a channel
        maybeStartNegotiations(norm, norm.remoteShutdown.get)


      case (norm: DATA_NORMAL, theirAdd: UpdateAddHtlc, OPEN) =>
        val theirAddExt = UpdateAddHtlcExt(theirAdd, norm.commitments.remoteInfo)
        val commits1 = norm.commitments.receiveAdd(add = theirAdd)
        BECOME(norm.copy(commitments = commits1), OPEN)
        events addReceived theirAddExt


      case (norm: DATA_NORMAL, msg: UpdateFulfillHtlc, OPEN) =>
        val (commits1, ourAdd) = norm.commitments.receiveFulfill(msg)
        val fulfill = RemoteFulfill(ourAdd, msg.paymentPreimage)
        // A preimage is stored here: if that fails, a channel does not take this fulfill, so its HTLC stays in place and is never signed off without a preimage
        events fulfillReceived fulfill
        BECOME(norm.copy(commitments = commits1), OPEN)


      case (norm: DATA_NORMAL, msg: UpdateFailHtlc, OPEN) =>
        val commits1 = norm.commitments.receiveFail(msg)
        BECOME(norm.copy(commitments = commits1), OPEN)


      case (norm: DATA_NORMAL, msg: UpdateFailMalformedHtlc, OPEN) =>
        val commits1 = norm.commitments.receiveFailMalformed(msg)
        BECOME(norm.copy(commitments = commits1), OPEN)


      case (norm: DATA_NORMAL, commitSig: CommitSig, OPEN) =>
        val (commits1, revocation) = norm.commitments.receiveCommit(commitSig)
        // If feerate update is required AND becomes possible then we schedule another check shortly
        if (norm.feeUpdateRequired) Rx.ioQueue.delay(1.second).foreach(_ => process(CMD_CHECK_FEERATE), none)
        StoreBecomeSend(norm.copy(commitments = commits1), OPEN, revocation)
        process(CMD_SIGN)


      case (norm: DATA_NORMAL, revocation: RevokeAndAck, OPEN) =>
        val commits1 = norm.commitments.receiveRevocation(revocation)
        val remoteRejects: Seq[RemoteReject] = norm.commitments.remoteChanges.signed.collect {
          case fail: UpdateFailHtlc => RemoteUpdateFail(fail, norm.commitments.remoteCommit.spec.findIncomingHtlcById(fail.id).get.add)
          case malform: UpdateFailMalformedHtlc => RemoteUpdateMalform(malform, norm.commitments.remoteCommit.spec.findIncomingHtlcById(malform.id).get.add)
        }

        StoreBecomeSend(norm.copy(commitments = commits1), OPEN)
        for (reject <- remoteRejects) events addRejectedRemotely reject
        events.notifyResolvers


      case (norm: DATA_NORMAL, remoteFee: UpdateFee, OPEN) =>
        val commits1 = norm.commitments.receiveFee(remoteFee)
        BECOME(norm.copy(commitments = commits1), OPEN)


      case (norm: DATA_NORMAL, remote: Shutdown, OPEN) =>
        val isTheirFinalScriptPubkeyValid = Closing.isValidFinalScriptPubkey(remote.scriptPubKey)
        if (!isTheirFinalScriptPubkeyValid) throw ChannelTransitionFail(norm.commitments.channelId, remote)
        if (norm.commitments.remoteHasUnsignedOutgoingHtlcs) throw ChannelTransitionFail(norm.commitments.channelId, remote)
        if (norm.commitments.remoteHasUnsignedOutgoingUpdateFee) throw ChannelTransitionFail(norm.commitments.channelId, remote)
        if (norm.commitments.localHasUnsignedOutgoingHtlcs) BECOME(norm.copy(remoteShutdown = remote.asSome), OPEN)
        else maybeStartNegotiations(norm, remote)

      // NEGOTIATIONS

      case (negs: DATA_NEGOTIATING, remote: ClosingSigned, OPEN) =>
        val signedClosingTx = Closing.checkClosingSignature(negs.commitments, negs.localShutdown.scriptPubKey, negs.remoteShutdown.scriptPubKey, remote)
        val firstClosingFee = Closing.firstClosingFee(negs.commitments, negs.localShutdown.scriptPubKey, negs.remoteShutdown.scriptPubKey, LNParams.feeRates.info.onChainFeeConf)
        if (negs.closingTxProposed.last.lastOption.map(_.localClosingSigned.feeSatoshis).contains(remote.feeSatoshis) || negs.closingTxProposed.flatten.size >= LNParams.maxNegotiationIterations) {
          val negs1 = negs.copy(bestUnpublishedClosingTxOpt = signedClosingTx.asSome)
          handleMutualClose(signedClosingTx, negs1)
        } else {
          val lastLocalClosingFee = negs.closingTxProposed.last.lastOption.map(_.localClosingSigned.feeSatoshis)
          val nextClosingFee = Closing.nextClosingFee(localClosingFee = lastLocalClosingFee.getOrElse(firstClosingFee), remoteClosingFee = remote.feeSatoshis)
          val (closingTx, closingSignedMsg) = Closing.makeClosingTx(negs.commitments, negs.localShutdown.scriptPubKey, negs.remoteShutdown.scriptPubKey, nextClosingFee)

          val proposed = ClosingTxProposed(closingTx.tx, closingSignedMsg)
          val closingTxProposed1 = negs.closingTxProposed match { case prev :+ current => prev :+ (current :+ proposed) map identity }
          val negs1 = negs.copy(bestUnpublishedClosingTxOpt = signedClosingTx.asSome, closingTxProposed = closingTxProposed1)

          if (lastLocalClosingFee contains nextClosingFee) {
            // Next computed fee is the same than the one we previously sent
            // this may happen due to rounding, anyway we can close now
            handleMutualClose(signedClosingTx, negs1)
          } else if (nextClosingFee == remote.feeSatoshis) {
            // Our next computed fee matches their, we have converged
            handleMutualClose(signedClosingTx, negs1)
            SEND(closingSignedMsg)
          } else {
            // Keep negotiating, our closing fees are different
            StoreBecomeSend(negs1, OPEN, closingSignedMsg)
          }
        }

      // OFFLINE IN PERSISTENT STATES

      case (data1: HasNormalCommitments, CMD_SOCKET_OFFLINE, WAIT_FUNDING_DONE | OPEN) =>
        // Do not persist if we had no proposed updates to protect against flapping channels
        val (data2, localProposedAdds, wasUpdated) = maybeRevertUnsignedOutgoing(data1)
        if (wasUpdated) StoreBecomeSend(data2, SLEEPING) else BECOME(data1, SLEEPING)
        for (add <- localProposedAdds) events addRejectedLocally ChannelOffline(add)

      // REESTABLISHMENT IN PERSISTENT STATES

      case (wait: DATA_WAIT_FOR_REMOTE_PUBLISH_FUTURE_COMMITMENT, CMD_SOCKET_ONLINE, SLEEPING) =>
        // There isn't much to do except asking them once again to publish their current commitment on chain
        CommsTower.workers.get(wait.commitments.remoteInfo.nodeSpecificPair).foreach(_ requestRemoteForceClose wait.channelId)
        BECOME(wait, CLOSING)


      // Only after a reconnect: initConnect runs on each new block and repeats CMD_SOCKET_ONLINE for live connections,
      // BOLT 2 allows channel_reestablish only after a reconnect and some peers fail or force-close a channel otherwise
      case (data1: HasNormalCommitments, CMD_SOCKET_ONLINE, SLEEPING) =>
        val myCurrentPoint = data1.commitments.localParams.keys.commitmentPoint(data1.commitments.localCommit.index)
        val yourLastSecret = data1.commitments.remotePerCommitmentSecrets.lastIndex.flatMap(data1.commitments.remotePerCommitmentSecrets.getHash).getOrElse(ByteVector32.Zeroes)
        val reestablish = ChannelReestablish(data1.channelId, data1.commitments.localCommit.index + 1, data1.commitments.remoteCommit.index, PrivateKey(yourLastSecret), myCurrentPoint)
        SEND(reestablish)


      case (wait: DATA_WAIT_FOR_FUNDING_CONFIRMED, _: ChannelReestablish, SLEEPING | WAIT_FUNDING_DONE) =>
        // We put back the watch (operation is idempotent) because corresponding event may have been already fired while we were in SLEEPING state
        LNParams.chainWallets.watcher ! WatchConfirmed(receiver, wait.commitments.commitInput.outPoint.txid, wait.commitments.commitInput.txOut.publicKeyScript, LNParams.minDepthBlocks, BITCOIN_FUNDING_DEPTHOK)
        wait.cancelTxs.foreach(watchCancelled)
        // Getting remote ChannelReestablish means our chain wallet is online (since we start connecting channels only after it becomes online), it makes sense to retry a funding broadcast here
        // A funding tx which is being cancelled would compete with a tx which takes its coins back
        if (wait.cancelTxs.isEmpty) wait.fundingTx.foreach(LNParams.chainWallets.lnWallet.broadcast)
        BECOME(wait, WAIT_FUNDING_DONE)


      case (wait: DATA_WAIT_FOR_FUNDING_LOCKED, _: ChannelReestablish, SLEEPING | WAIT_FUNDING_DONE) =>
        // At this point funding tx already has a desired number of confirmations
        BECOME(wait, WAIT_FUNDING_DONE)
        SEND(wait.lastSent)


      case (norm: DATA_NORMAL, reestablish: ChannelReestablish, SLEEPING) =>
        var sendQueue = Queue.empty[LightningMessage]

        reestablish match {
          case rs if !Helpers.checkLocalCommit(norm, rs.nextRemoteRevocationNumber) =>
            // If NextRemoteRevocationNumber is greater than our local commitment index, it means that either we are using an outdated commitment, or they are lying
            // we need to make sure that the last PerCommitmentSecret that they claim to have received from us is correct for that NextRemoteRevocationNumber - 1
            if (norm.commitments.localParams.keys.commitmentSecret(rs.nextRemoteRevocationNumber - 1) == rs.yourLastPerCommitmentSecret) {
              CommsTower.workers.get(norm.commitments.remoteInfo.nodeSpecificPair).foreach(_ requestRemoteForceClose norm.channelId)
              StoreBecomeSend(DATA_WAIT_FOR_REMOTE_PUBLISH_FUTURE_COMMITMENT(norm.commitments, rs), CLOSING)
            } else throw ChannelTransitionFail(norm.commitments.channelId, reestablish)

          case rs if !Helpers.checkRemoteCommit(norm, rs.nextLocalCommitmentNumber) =>
            // If NextRemoteRevocationNumber is more than one more our remote commitment index, it means that either we are using an outdated commitment, or they are lying
            // there is no way to make sure if they are saying the truth or not, the best thing to do is ask them to publish their commitment right now
            // note that if they don't comply, we could publish our own commitment (it is not stale, otherwise we would be in the case above)
            CommsTower.workers.get(norm.commitments.remoteInfo.nodeSpecificPair).foreach(_ requestRemoteForceClose norm.channelId)
            StoreBecomeSend(DATA_WAIT_FOR_REMOTE_PUBLISH_FUTURE_COMMITMENT(norm.commitments, rs), CLOSING)

          case rs =>
            // Send FundingLocked with alias TLV if: (a) channel just confirmed (index==0) OR
            // (b) we don't yet know the remote alias (prompts peer to send back their channel_ready with alias TLV)
            if (rs.nextLocalCommitmentNumber == 1 && norm.commitments.localCommit.index == 0 || norm.commitments.remoteAlias.isEmpty) {
              val nextPerCommitmentPoint = norm.commitments.localParams.keys.commitmentPoint(index = 1L)
              val ourAlias = ChannelNormal.stableAlias(norm.commitments.channelId)
              val aliasTlv = TlvStream[FundingLockedTlv](FundingLockedTlv.ShortChannelIdAlias(ourAlias))
              sendQueue :+= FundingLocked(norm.commitments.channelId, nextPerCommitmentPoint, aliasTlv)
            }

            def resendRevocation: Unit =
              if (norm.commitments.localCommit.index == rs.nextRemoteRevocationNumber + 1) {
                val localPerCommitmentSecret = norm.commitments.localParams.keys.commitmentSecret(norm.commitments.localCommit.index - 1)
                val localNextPerCommitmentPoint = norm.commitments.localParams.keys.commitmentPoint(norm.commitments.localCommit.index + 1)
                sendQueue :+= RevokeAndAck(norm.channelId, localPerCommitmentSecret, localNextPerCommitmentPoint)
              } else if (norm.commitments.localCommit.index != rs.nextRemoteRevocationNumber) {
                // Sync has failed, no sense to continue normally, force-close it
                throw ChannelTransitionFail(norm.channelId, reestablish)
              }

            norm.commitments.remoteNextCommitInfo match {
              case _ if norm.commitments.remoteNextCommitInfo.isRight && norm.commitments.remoteCommit.index + 1 == rs.nextLocalCommitmentNumber => resendRevocation
              case Left(waitingForRevocation) if waitingForRevocation.nextRemoteCommit.index + 1 == rs.nextLocalCommitmentNumber => resendRevocation

              case Left(waitingForRevocation) if waitingForRevocation.nextRemoteCommit.index == rs.nextLocalCommitmentNumber =>
                if (norm.commitments.localCommit.index <= waitingForRevocation.sentAfterLocalCommitIndex) resendRevocation
                (norm.commitments.localChanges.signed :+ waitingForRevocation.sent).foreach(change => sendQueue :+= change)
                if (norm.commitments.localCommit.index > waitingForRevocation.sentAfterLocalCommitIndex) resendRevocation

              case _ =>
                // Sync has failed, no sense to continue normally, force-close it
                throw ChannelTransitionFail(norm.channelId, reestablish)
            }

            BECOME(data1 = norm, state1 = OPEN)
            // A peer forgets our updates which we have not signed before a disconnect, so those which we still have are sent again
            SEND(sendQueue ++ norm.commitments.localChanges.proposed ++ norm.localShutdown:_*)
            events.notifyResolvers
        }


      case (data1: DATA_NEGOTIATING, _: ChannelReestablish, SLEEPING) if data1.commitments.localParams.isFunder =>
        // We could use the last ClosingSigned we sent, but network fees may have changed while we were offline so it is better to restart from scratch
        val (closingTx, closingSigned) = Closing.makeFirstClosingTx(data1.commitments, data1.localShutdown.scriptPubKey, data1.remoteShutdown.scriptPubKey, LNParams.feeRates.info.onChainFeeConf)
        StoreBecomeSend(data1.modify(_.closingTxProposed).using(_ :+ ClosingTxProposed(closingTx.tx, closingSigned).asList), OPEN, data1.localShutdown, closingSigned)


      case (data1: DATA_NEGOTIATING, _: ChannelReestablish, SLEEPING) =>
        val closingTxProposed1 = if (data1.closingTxProposed.last.isEmpty) data1.closingTxProposed else data1.closingTxProposed :+ Nil
        StoreBecomeSend(data1.copy(closingTxProposed = closingTxProposed1), OPEN, data1.localShutdown)

      // Closing phase

      case (data1: DATA_CLOSING, _: ChannelReestablish, CLOSING) =>
        val error = Fail(data1.channelId, s"funding tx has been spent")
        SEND(error)


      case (closing: DATA_CLOSING, WatchEventSpent(BITCOIN_OUTPUT_SPENT, tx), CLOSING) =>
        // Peer might have just used a preimage on chain to claim our timeout HTLCs UTXO: consider a payment sent then
        val remoteFulfills = Closing.extractPreimages(closing.commitments, tx).map(RemoteFulfill.tupled)
        val settledOutgoingHtlcIds = remoteFulfills.map(_.ourAdd.id)

        val rev1 = closing.revokedCommitPublished.map { revokedCommit =>
          // This might be further spend of success/timeout UTXO from an old revoked state which peer has published previously
          val (claimTxs, rev1) = Closing.claimRevokedHtlcTxOutputs(closing.commitments, revokedCommit, tx, LNParams.feeRates.info.onChainFeeConf.feeEstimator)
          // A penalty tx may have been made before an app was started once again: it is not among new ones then, and an output which it takes is watched all the same
          for (index <- Closing.punishedOutputs(rev1, tx)) LNParams.chainWallets.watcher ! WatchSpent(receiver, tx, index, BITCOIN_OUTPUT_SPENT)
          for (claimTx <- claimTxs) LNParams.chainWallets.watcher ! PublishAsap(claimTx)
          rev1
        }

        // Proceed as if we have normally received preimages off chain, mark related outgoing HTLCs as settled
        val closing1 = closing.modify(_.commitments.postCloseOutgoingResolvedIds).using(_ ++ settledOutgoingHtlcIds)
        // An HTLC which is settled is not followed any more, so its preimage is stored before that: an app may be stopped right after a channel is stored
        remoteFulfills foreach events.fulfillReceived
        // An output in local/remote/revoked commit was spent, add it to irrevocably spent once confirmed
        // What is done then can not be undone: a payment is failed, a channel is removed. A block may still be replaced by one which has another tx instead, so one confirmation is not enough
        // This is asked for only once a preimage is stored: a channel whose tx gets confirmed may be removed, and a preimage which is not stored by then is lost with it
        // It is asked for before a channel is stored: a tx which is in a chain already is not reported once again if that fails
        LNParams.chainWallets.watcher ! WatchConfirmed(receiver, tx, event = BITCOIN_TX_CONFIRMED(tx), minDepth = LNParams.minDepthBlocks)
        StoreBecomeSend(closing1.copy(revokedCommitPublished = rev1), CLOSING)
        // There will be no state update
        events.notifyResolvers


      case (closing: DATA_CLOSING, event: WatchEventConfirmed, CLOSING) =>
        val lcp1Opt = for (lcp <- closing.localCommitPublished) yield Closing.updateLocalCommitPublished(lcp, event.txConfirmedAt)
        val rcp1Opt = for (rcp <- closing.remoteCommitPublished) yield Closing.updateRemoteCommitPublished(rcp, event.txConfirmedAt)
        val fcp1Opt = for (fcp <- closing.futureRemoteCommitPublished) yield Closing.updateRemoteCommitPublished(fcp, event.txConfirmedAt)
        val rcp1NextOpt = for (rcp <- closing.nextRemoteCommitPublished) yield Closing.updateRemoteCommitPublished(rcp, event.txConfirmedAt)
        val revCp1Opt = for (revokedCp <- closing.revokedCommitPublished) yield Closing.updateRevokedCommitPublished(revokedCp, event.txConfirmedAt)

        val closing1: DATA_CLOSING =
          DATA_CLOSING(closing.commitments, closing.waitingSince, closing.mutualCloseProposed,
            closing.mutualClosePublished, lcp1Opt, rcp1Opt, rcp1NextOpt, fcp1Opt, revCp1Opt)

        val overRiddenHtlcs = Closing.overriddenOutgoingHtlcs(closing1, event.txConfirmedAt.tx)
        val (timedOutHtlcs, isDustOutgoingHtlcs) = Closing.isClosingTypeAlreadyKnown(closing1) map {
          case local: Closing.LocalClose => Closing.timedoutHtlcs(closing1.commitments, local.localCommit, local.localCommitPublished, event.txConfirmedAt.tx)
          case remote: Closing.RemoteClose => Closing.timedoutHtlcs(closing1.commitments, remote.remoteCommit, remote.remoteCommitPublished, event.txConfirmedAt.tx)
          case _: Closing.MutualClose | _: Closing.RecoveryClose | _: Closing.RevokedClose => (Set.empty, false)
        } getOrElse (Set.empty, false)

        val settledOutgoingHtlcIds = (overRiddenHtlcs ++ timedOutHtlcs).map(_.id)
        val closing2 = closing1.modify(_.commitments.postCloseOutgoingResolvedIds).using(_ ++ settledOutgoingHtlcIds)

        val isClosed: Boolean =
          closing1.mutualClosePublished.contains(event.txConfirmedAt.tx) || lcp1Opt.exists(Closing.isLocalCommitDone(closing2.commitments, _, LNParams.blockCount.get)) || isRemoteCommitDone(closing2, LNParams.blockCount.get) ||
            revCp1Opt.exists(Closing.isRevokedCommitDone) || fcp1Opt.exists(Closing.isRemoteCommitDone)

        StoreBecomeSend(closing2, CLOSING)
        // An HTLC whose payment is resolved already is not failed here: a preimage of one part of a payment resolves its other parts too, and their outputs may be taken back later
        for (add <- overRiddenHtlcs ++ timedOutHtlcs if !closing.commitments.postCloseOutgoingResolvedIds.contains(add.id)) events addRejectedLocally InPrincipleNotSendable(localAdd = add)

        Helpers.chainFeePaid(event.txConfirmedAt.tx, closing1).foreach { chainFee =>
          // This happens when we get a confimed (mutual or commit)-as-funder/timeout/success tx
          bag.addChannelTxFee(chainFee, event.txConfirmedAt.tx.txid.toHex, ChannelTxFeesTable.TAG_CHAIN_FEE)
        }

        if (isDustOutgoingHtlcs) bag.db txWrap {
          // This happens when we get a confirmed local/remote commit with dusty outgoing HTLCs which would never reach a chain now, record their values as loss
          for (add <- timedOutHtlcs) bag.addChannelTxFee(add.amountMsat.truncateToSatoshi, add.paymentHash.toHex + add.id, ChannelTxFeesTable.TAG_DUSTY_HTLC)
        }

        if (isClosed) removeFromDb(closing2)


      case (closing: DATA_CLOSING, CurrentBlockCount(tip), CLOSING) =>
        lazy val feeEstimator = LNParams.feeRates.info.onChainFeeConf.feeEstimator
        // Their commit tx may have an output of our HTLC and no tx of ours which takes it back: a fee was more than that HTLC is worth when their commit tx was seen
        // A fee may be lower by now, so a tx is made once it is worth it: a peer can not take that output with a preimage after such a tx is in a chain
        val rcp1Opt = for (rcp <- closing.remoteCommitPublished) yield Closing.withMissingHtlcTimeoutClaims(closing.commitments, rcp, feeEstimator)
        val rcp1NextOpt = for (rcp <- closing.nextRemoteCommitPublished) yield Closing.withMissingHtlcTimeoutClaims(closing.commitments, rcp, feeEstimator)
        val closing1 = closing.copy(remoteCommitPublished = rcp1Opt, nextRemoteCommitPublished = rcp1NextOpt)

        if (closing1 != closing) {
          StoreBecomeSend(closing1, CLOSING)
          val oldTimeoutTxs = remoteCommitsPublished(closing).flatMap(_.claimHtlcTimeoutTxs)
          val newTimeoutTxs = remoteCommitsPublished(closing1).flatMap(_.claimHtlcTimeoutTxs)
          for (tx <- newTimeoutTxs diff oldTimeoutTxs) LNParams.chainWallets.watcher ! PublishAsap(tx)
        }

        // An output which is still not worth a fee long after a timeout is given up, but only once a server tells that it is still there
        // A tx which takes it may be in a chain and unknown to us yet: this is so right after an app is started or gets its connection back
        val abandoned = for (rcp <- remoteCommitsPublished(closing1); (add, outPoint) <- Closing.abandonedOutgoingHtlcs(closing1.commitments, rcp, tip)) yield (rcp, add, outPoint)

        for ((rcp, add, outPoint) <- abandoned if !closing1.commitments.postCloseOutgoingResolvedIds.contains(add.id)) {
          val scriptHash = ElectrumClient.computeScriptHash(rcp.commitTx.txOut(outPoint.index.toInt).publicKeyScript)
          LNParams.chainWallets.pool.tell(ElectrumClient.ScriptHashListUnspent(scriptHash), receiver)
        }

        // An output whose payment is resolved is given up by time alone, and so is an output of an incoming HTLC whose preimage has not come: no tx tells about that, so it is checked here if a channel is done
        val isLocalCommitDone = closing1.localCommitPublished.exists(Closing.isLocalCommitDone(closing1.commitments, _, tip))
        if (!isRemovedFromDb && (isLocalCommitDone || isRemoteCommitDone(closing1, tip))) removeFromDb(closing1)


      case (closing: DATA_CLOSING, ElectrumClient.ScriptHashListUnspentResponse(_, unspents), CLOSING) =>
        val unspentOutPoints = unspents.map(_.outPoint).toSet

        val abandonedHtlcs = for {
          rcp <- remoteCommitsPublished(closing)
          (add, outPoint) <- Closing.abandonedOutgoingHtlcs(closing.commitments, rcp, LNParams.blockCount.get)
          if unspentOutPoints.contains(outPoint) && !closing.commitments.postCloseOutgoingResolvedIds.contains(add.id)
        } yield add

        if (abandonedHtlcs.nonEmpty) {
          // Nobody has taken an output of our HTLC long after a timeout, and a payment which we relay can not wait much longer: its incoming HTLC is to be failed well before a timeout of its own
          val closing1 = closing.modify(_.commitments.postCloseOutgoingResolvedIds).using(_ ++ abandonedHtlcs.map(_.id))
          StoreBecomeSend(closing1, CLOSING)

          for (add <- abandonedHtlcs) events addRejectedLocally InPrincipleNotSendable(localAdd = add)
          // An amount of an HTLC stays in an output which we do not take, record it as loss
          bag.db txWrap { for (add <- abandonedHtlcs) bag.addChannelTxFee(add.amountMsat.truncateToSatoshi, add.paymentHash.toHex + add.id, ChannelTxFeesTable.TAG_DUSTY_HTLC) }
          if (isRemoteCommitDone(closing1, LNParams.blockCount.get)) removeFromDb(closing1)
        }


      case (closing: DATA_CLOSING, cmd: CMD_FULFILL_HTLC, CLOSING)
        // We get a preimage when channel is already closed, so we need to try to redeem payments on chain
        if closing.commitments.latestReducedRemoteSpec.findOutgoingHtlcById(cmd.theirAdd.id).isDefined =>
        val (commits1, ourFulfillMsg) = closing.commitments.sendFulfill(cmd)
        val conf = LNParams.feeRates.info.onChainFeeConf

        val rcp1NextOpt = for {
          rcp <- closing.nextRemoteCommitPublished
          nextRemoteCommit <- commits1.remoteNextCommitInfo.left.toOption.map(_.nextRemoteCommit)
        } yield Closing.withNewHtlcClaims(rcp, Closing.claimRemoteCommitTxOutputs(commits1, nextRemoteCommit, rcp.commitTx, conf.feeEstimator))

        val lcp1Opt = for (lcp <- closing.localCommitPublished) yield Closing.withNewHtlcClaims(lcp, Closing.claimCurrentLocalCommitTxOutputs(commits1, lcp.commitTx, conf))
        val rcp1Opt = for (rcp <- closing.remoteCommitPublished) yield Closing.withNewHtlcClaims(rcp, Closing.claimRemoteCommitTxOutputs(commits1, commits1.remoteCommit, rcp.commitTx, conf.feeEstimator))
        val closing1 = closing.copy(commitments = commits1, localCommitPublished = lcp1Opt, remoteCommitPublished = rcp1Opt, nextRemoteCommitPublished = rcp1NextOpt)
        StoreBecomeSend(closing1, CLOSING, ourFulfillMsg)
        for (rcp <- rcp1NextOpt) doPublish(rcp, commits1)
        for (rcp <- rcp1Opt) doPublish(rcp, commits1)
        for (lcp <- lcp1Opt) doPublish(lcp, commits1)

      // RESTORING FROM STORED DATA

      case (null, data1: DATA_CLOSING, -1) =>
        // A tx which was seen may never get into a chain: another one may take a funding output in its place, and a revoked commit tx of a peer is one of those
        // A watcher of an app which is started knows nothing of that output, so it is watched once again until one of commit txs is confirmed
        if (Closing.isClosingTypeAlreadyKnown(data1).isEmpty) watchConfirmedSpent(data1.commitments, watchConfirmed = false, watchSpent = true)
        data1.mutualClosePublished.foreach(doPublish)
        for (lcp <- data1.localCommitPublished) doPublish(lcp, data1.commitments)
        for (rcp <- data1.remoteCommitPublished) doPublish(rcp, data1.commitments)
        data1.revokedCommitPublished.foreach(doPublish)
        for (rcp <- data1.nextRemoteCommitPublished) doPublish(rcp, data1.commitments)
        for (rcp <- data1.futureRemoteCommitPublished) doPublish(rcp, data1.commitments)
        BECOME(data1, CLOSING)


      case (null, data1: DATA_WAIT_FOR_FUNDING_CONFIRMED, -1) =>
        watchConfirmedSpent(data1.commitments, watchConfirmed = true, watchSpent = true)
        data1.cancelTxs.foreach(watchCancelled)
        BECOME(data1, SLEEPING)


      case (null, data1: HasNormalCommitments, -1) =>
        watchConfirmedSpent(data1.commitments, watchConfirmed = false, watchSpent = true)
        // An app could have been stopped while a channel was open: what is stored has unsigned updates then, they are dropped as on any disconnect
        BECOME(maybeRevertUnsignedOutgoing(data1)._1, SLEEPING)


      case (_, remote: Fail, _) =>
        // Convert remote error to local exception, it will be dealt with upstream
        throw RemoteErrorException(ErrorExt extractDescription remote)


      // ChannelMaster forwards each ChannelUpdate from a peer (gossip too) to all its channels, a waiting channel skips those for other channels
      case (wait @ (_: DATA_WAIT_FOR_FUNDING_CONFIRMED | _: DATA_WAIT_FOR_FUNDING_LOCKED), msg: LightningMessage, _) if !msg.isInstanceOf[ChannelUpdate] =>
        // A dropped message may keep a channel from opening, so it is worth a trace
        LNParams.logBag.put(s"channel-ignored-message ${wait.getClass.getSimpleName}", s"${msg.getClass.getSimpleName} in state=$state")


      case _ =>
    }

  def nextFeerate(norm: DATA_NORMAL, threshold: Double): Option[FeeratePerKw] =
    newFeerate(LNParams.feeRates.info, norm.commitments.localCommit.spec, threshold)

  private def maybeRevertUnsignedOutgoing(data1: HasNormalCommitments) = {
    // Our fulfills are not reverted: a peer may know their preimages already, so we need them to take HTLCs on chain if a peer does not sign
    val (localFulfills, localRevertible) = data1.commitments.localChanges.proposed.partition { case _: UpdateFulfillHtlc => true case _ => false }
    val hadProposed = data1.commitments.remoteChanges.proposed.nonEmpty || localRevertible.nonEmpty
    val remoteProposed = data1.commitments.remoteChanges.proposed.collect { case updateAddHtlc: UpdateAddHtlc => updateAddHtlc }
    val localProposed = localRevertible.collect { case updateAddHtlc: UpdateAddHtlc => updateAddHtlc }

    val commitsNoChanges = data1.commitments.modify(_.remoteChanges.proposed).setTo(Nil).modify(_.localChanges.proposed).setTo(localFulfills)
    val commitsNoRemoteUpdates = commitsNoChanges.modify(_.remoteNextHtlcId).using(_ - remoteProposed.size)
    val commits = commitsNoRemoteUpdates.modify(_.localNextHtlcId).using(_ - localProposed.size)
    (data1 withNewCommits commits, localProposed, hadProposed)
  }

  private def handleChannelForceClosing(prev: HasNormalCommitments)(turnIntoClosing: HasNormalCommitments => DATA_CLOSING): Unit = {
    val (closing1: DATA_CLOSING, localProposedAdds, _) = turnIntoClosing.andThen(maybeRevertUnsignedOutgoing)(prev)
    // Here we don't care whether there were proposed updates since data type changes to CLOSING anyway
    StoreBecomeSend(closing1, CLOSING)

    // Unsigned outgoing HTLCs should be failed right away on any force-closing
    for (add <- localProposedAdds) events addRejectedLocally ChannelNotAbleToSend(add)
    // In case if force-closing happens when we have a cross-signed mutual tx
    closing1.mutualClosePublished.foreach(doPublish)
  }

  private def maybeStartNegotiations(data1: DATA_NORMAL, remote: Shutdown): Unit = {
    val local = data1.localShutdown getOrElse Shutdown(data1.channelId, data1.commitments.localParams.defaultFinalScriptPubKey)

    if (data1.commitments.hasPendingHtlcsOrFeeUpdate) {
      StoreBecomeSend(data1.copy(localShutdown = local.asSome, remoteShutdown = remote.asSome), OPEN, local)
    } else if (data1.commitments.localParams.isFunder) {
      val (closingTx, closingSigned) = Closing.makeFirstClosingTx(data1.commitments, local.scriptPubKey, remote.scriptPubKey, LNParams.feeRates.info.onChainFeeConf)
      val data2 = DATA_NEGOTIATING(data1.commitments, local, remote, List(ClosingTxProposed(closingTx.tx, closingSigned) :: Nil), bestUnpublishedClosingTxOpt = None)
      if (data1.localShutdown.isDefined) StoreBecomeSend(data2, OPEN, closingSigned)
      else StoreBecomeSend(data2, OPEN, local, closingSigned)
    } else {
      val data2 = DATA_NEGOTIATING(data1.commitments, local, remote)
      if (data1.localShutdown.isDefined) StoreBecomeSend(data2, OPEN)
      else StoreBecomeSend(data2, OPEN, local)
    }
  }

  private def handleMutualClose(closingTx: Transaction, data1: DATA_NEGOTIATING): Unit = {
    val data2 = data1.toClosed.copy(mutualClosePublished = closingTx :: Nil)
    BECOME(STORE(data2), CLOSING)
    doPublish(closingTx)
  }

  private def handleMutualClose(closingTx: Transaction, data1: DATA_CLOSING): Unit = {
    val data2 = data1.copy(mutualClosePublished = data1.mutualClosePublished :+ closingTx)
    BECOME(STORE(data2), CLOSING)
    doPublish(closingTx)
  }

  private def spendLocalCurrent(data1: HasNormalCommitments, cmd: Command): Unit = data1 match {
    case _: DATA_WAIT_FOR_REMOTE_PUBLISH_FUTURE_COMMITMENT => throw CMDException(CMD_CLOSE.AWAITING_REMOTE_FORCE_CLOSE, cmd)
    case closing: DATA_CLOSING if closing.futureRemoteCommitPublished.isDefined => throw CMDException(CMD_CLOSE.AWAITING_REMOTE_FORCE_CLOSE, cmd)
    case closing: DATA_CLOSING if closing.localCommitPublished.isDefined => throw CMDException(CMD_CLOSE.ALREADY_IN_PROGRESS, cmd)
    // Our commit tx spends a funding tx which is being cancelled: a channel would wait for it forever and forget about that
    case wait: DATA_WAIT_FOR_FUNDING_CONFIRMED if wait.cancelTxs.nonEmpty => throw CMDException(CMD_CLOSE.ALREADY_IN_PROGRESS, cmd)

    case _ =>
      val commitTx = data1.commitments.localCommit.publishableTxs.commitTx.tx
      val lcp = Closing.claimCurrentLocalCommitTxOutputs(data1.commitments, commitTx, LNParams.feeRates.info.onChainFeeConf)

      handleChannelForceClosing(data1) {
        case some: DATA_CLOSING => some.copy(localCommitPublished = lcp.asSome)
        case some: DATA_NEGOTIATING => some.toClosed.copy(localCommitPublished = lcp.asSome)
        case _ => DATA_CLOSING(data1.commitments, System.currentTimeMillis, localCommitPublished = lcp.asSome)
      }

      doPublish(lcp, data1.commitments)
  }

  private def handleRemoteSpentCurrent(commitTx: Transaction, data1: HasNormalCommitments): Unit = {
    val rcp = Closing.claimRemoteCommitTxOutputs(data1.commitments, data1.commitments.remoteCommit, commitTx, LNParams.feeRates.info.onChainFeeConf.feeEstimator)

    handleChannelForceClosing(data1) {
      case some: DATA_CLOSING => some.copy(remoteCommitPublished = rcp.asSome)
      case some: DATA_NEGOTIATING => some.toClosed.copy(remoteCommitPublished = rcp.asSome)
      case some: DATA_WAIT_FOR_FUNDING_CONFIRMED => DATA_CLOSING(some.commitments, System.currentTimeMillis, remoteCommitPublished = rcp.asSome)
      case _ => DATA_CLOSING(data1.commitments, System.currentTimeMillis, remoteCommitPublished = rcp.asSome)
    }

    doPublish(rcp, data1.commitments)
  }

  private def handleRemoteSpentNext(commitTx: Transaction, data1: HasNormalCommitments): Unit = {
    val nextRemoteCommit: RemoteCommit = data1.commitments.remoteNextCommitInfo.left.get.nextRemoteCommit
    val rcp = Closing.claimRemoteCommitTxOutputs(data1.commitments, nextRemoteCommit, commitTx, LNParams.feeRates.info.onChainFeeConf.feeEstimator)

    handleChannelForceClosing(data1) {
      case some: DATA_CLOSING => some.copy(nextRemoteCommitPublished = rcp.asSome)
      case some: DATA_NEGOTIATING => some.toClosed.copy(nextRemoteCommitPublished = rcp.asSome)
      case _ => DATA_CLOSING(data1.commitments, System.currentTimeMillis, nextRemoteCommitPublished = rcp.asSome)
    }

    doPublish(rcp, data1.commitments)
  }

  private def handleRemoteSpentFuture(commitTx: Transaction, commits: NormalCommits): Unit = {
    val claimMainOutputTx = Closing.claimRemoteMainOutput(commits, commitTx, LNParams.feeRates.info.onChainFeeConf.feeEstimator)
    val remoteCommitPublished = RemoteCommitPublished(commitTx, claimMainOutputTx, claimHtlcSuccessTxs = Nil, claimHtlcTimeoutTxs = Nil)
    val closing = DATA_CLOSING(commits, System.currentTimeMillis, futureRemoteCommitPublished = remoteCommitPublished.asSome)
    StoreBecomeSend(closing, CLOSING)
    doPublish(remoteCommitPublished, commits)
  }

  private def handleRemoteSpentOther(tx: Transaction, data1: HasNormalCommitments): Unit = {
    Closing.claimRevokedRemoteCommitTxOutputs(data1.commitments, tx, bag, LNParams.feeRates.info.onChainFeeConf.feeEstimator) match {
      // This is most likely an old revoked state, but it might not be in some kind of exceptional circumstance (private keys leakage, old backup etc)

      case Some(revCp) =>
        handleChannelForceClosing(data1) {
          case some: DATA_CLOSING => some.copy(revokedCommitPublished = some.revokedCommitPublished :+ revCp)
          case _ => DATA_CLOSING(data1.commitments, System.currentTimeMillis, revokedCommitPublished = revCp :: Nil)
        }

        doPublish(revCp)

      case None =>
        // It is dagerous to publish our commit here (for example when we restore state from an old backup)
        // thanks to remote static key we get the rest of channel balance back anyway so it's not too bad
        handleRemoteSpentFuture(tx, data1.commitments)
    }
  }

  // Publish handlers

  private def doPublish(closingTx: Transaction): Unit = {
    LNParams.chainWallets.watcher ! WatchConfirmed(receiver, closingTx, BITCOIN_TX_CONFIRMED(closingTx), minDepth = LNParams.minDepthBlocks)
    LNParams.chainWallets.watcher ! PublishAsap(closingTx)
  }

  private def publishIfNeeded(txes: Iterable[Transaction], fcc: ForceCloseCommitPublished): Unit =
    txes.filterNot(fcc.isIrrevocablySpent).map(PublishAsap).foreach(event => LNParams.chainWallets.watcher ! event)

  // Watch utxos only we can spend to get basically resolved
  private def watchConfirmedIfNeeded(txes: Iterable[Transaction], fcc: ForceCloseCommitPublished): Unit =
    txes.filterNot(fcc.isIrrevocablySpent).map(BITCOIN_TX_CONFIRMED).foreach { replyEvent =>
      LNParams.chainWallets.watcher ! WatchConfirmed(receiver, replyEvent.tx, replyEvent, minDepth = LNParams.minDepthBlocks)
    }

  // Watch utxos that both we and peer can spend to get triggered (spent, but not confirmed yet)
  private def watchSpentIfNeeded(parentTx: Transaction, txes: Iterable[Transaction], fcc: ForceCloseCommitPublished): Unit =
    txes.filterNot(fcc.isIrrevocablySpent).map(_.txIn.head.outPoint.index.toInt).foreach { outPointIndex =>
      LNParams.chainWallets.watcher ! WatchSpent(receiver, parentTx, outPointIndex, BITCOIN_OUTPUT_SPENT)
    }

  private def doPublish(lcp: LocalCommitPublished, commits: NormalCommits): Unit = {
    publishIfNeeded(List(lcp.commitTx) ++ lcp.claimMainDelayedOutputTx ++ lcp.htlcSuccessTxs ++ lcp.htlcTimeoutTxs ++ lcp.claimHtlcDelayedTxs, lcp)
    watchConfirmedIfNeeded(List(lcp.commitTx) ++ lcp.claimMainDelayedOutputTx ++ lcp.claimHtlcDelayedTxs, lcp)
    watchSpentIfNeeded(lcp.commitTx, lcp.htlcSuccessTxs ++ lcp.htlcTimeoutTxs, lcp)
    // An output of an incoming HTLC whose preimage is not known has no tx of ours yet, a channel waits until someone takes it
    for ((_, outPoint) <- Closing.incomingHtlcOutputs(commits.localCommit) if outPoint.txid == lcp.commitTx.txid && !lcp.irrevocablySpent.contains(outPoint)) LNParams.chainWallets.watcher ! WatchSpent(receiver, lcp.commitTx, outPoint.index.toInt, BITCOIN_OUTPUT_SPENT)
  }

  private def doPublish(rcp: RemoteCommitPublished, commits: NormalCommits): Unit = {
    publishIfNeeded(rcp.claimMainOutputTx ++ rcp.claimHtlcSuccessTxs ++ rcp.claimHtlcTimeoutTxs, rcp)
    watchSpentIfNeeded(rcp.commitTx, rcp.claimHtlcTimeoutTxs ++ rcp.claimHtlcSuccessTxs, rcp)
    watchConfirmedIfNeeded(List(rcp.commitTx) ++ rcp.claimMainOutputTx, rcp)

    // A tx which takes our HTLC back after a timeout is not made when its fee is more than that HTLC is worth, and a peer can still take such an HTLC with a preimage
    // So an output of each HTLC of ours is watched on its own: a preimage is a proof of a payment which we send, and a payment which we relay is fulfilled for us with it
    // It is watched until a tx which takes it is confirmed, whatever is known about its HTLC by then: an app which is started is to see that tx once again for a channel to get done
    for ((_, outPoint) <- Closing.outgoingHtlcOutputs(commits, rcp.commitTx) if !rcp.irrevocablySpent.contains(outPoint)) LNParams.chainWallets.watcher ! WatchSpent(receiver, rcp.commitTx, outPoint.index.toInt, BITCOIN_OUTPUT_SPENT)
    // The same for an output of an incoming HTLC whose preimage is not known yet
    for ((_, outPoint) <- Closing.incomingHtlcOutputs(commits, rcp.commitTx) if !rcp.irrevocablySpent.contains(outPoint)) LNParams.chainWallets.watcher ! WatchSpent(receiver, rcp.commitTx, outPoint.index.toInt, BITCOIN_OUTPUT_SPENT)
  }

  private def remoteCommitsPublished(closing: DATA_CLOSING): List[RemoteCommitPublished] = closing.remoteCommitPublished.toList ++ closing.nextRemoteCommitPublished

  private def isRemoteCommitDone(closing: DATA_CLOSING, tip: Long): Boolean = remoteCommitsPublished(closing).exists(Closing.isRemoteCommitDone(closing.commitments, _, tip))

  // A channel which is removed stays in memory until an app is stopped and still gets new blocks
  // It may be stored once again after that, on a new address of a peer for one: it is not in a database only until then
  private var isRemovedFromDb: Boolean = false

  override def StoreBecomeSend(data1: PersistentChannelData, state1: Int, lnMessage: LightningMessage*): Unit = {
    isRemovedFromDb = false
    super.StoreBecomeSend(data1, state1, lnMessage:_*)
  }

  private def removeFromDb(data1: HasNormalCommitments): Unit = {
    bag.db txWrap {
      // We only remove a channel from db here, it will disapper on next restart
      // A short id from a channel update is not used here: it may be an alias which a peer has chosen
      bag.rmHtlcInfos(ChannelNormal htlcInfoId data1.commitments)
      bag.delete(data1.channelId)
    }

    // This is set only once a channel is removed for sure: it is tried once again on a next block otherwise
    isRemovedFromDb = true
  }

  private def doPublish(rcp: RevokedCommitPublished): Unit = {
    publishIfNeeded(rcp.claimMainOutputTx ++ rcp.mainPenaltyTx ++ rcp.htlcPenaltyTxs ++ rcp.claimHtlcDelayedPenaltyTxs, rcp)
    watchSpentIfNeeded(rcp.commitTx, rcp.mainPenaltyTx ++ rcp.htlcPenaltyTxs, rcp)
    watchConfirmedIfNeeded(List(rcp.commitTx) ++ rcp.claimMainOutputTx, rcp)
  }
}
