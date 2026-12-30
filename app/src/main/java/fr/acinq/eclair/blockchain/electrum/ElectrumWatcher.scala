/*
 * Copyright 2019 ACINQ SAS
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package fr.acinq.eclair.blockchain.electrum


import akka.actor.{Actor, ActorLogging, ActorRef, OneForOneStrategy, Props, Stash, SupervisorStrategy, Terminated}
import fr.acinq.bitcoin.{BlockHeader, ByteVector32, Satoshi, Script, ScriptFlags, Transaction}
import fr.acinq.eclair.blockchain._
import fr.acinq.eclair.blockchain.electrum.Blockchain.RETARGETING_PERIOD
import fr.acinq.eclair.blockchain.electrum.ElectrumClient.computeScriptHash
import fr.acinq.eclair.blockchain.electrum.ElectrumWatcher.{ChannelTxsNotSeen, CheckPublished, PublishedTx, RunningCheck}
import fr.acinq.eclair.blockchain.electrum.db.HeaderDb
import fr.acinq.eclair.channel.{BITCOIN_FUNDING_DEPTHOK, BITCOIN_PARENT_TX_CONFIRMED}
import fr.acinq.eclair.transactions.Scripts
import immortan.LNParams
import scodec.bits.ByteVector

import scala.annotation.tailrec
import scala.collection.immutable.{Queue, SortedMap}
import scala.concurrent.duration._
import scala.util.Try


class ElectrumWatcher(client: ActorRef, chainSync: ActorRef, headerDb: HeaderDb) extends Actor with Stash with ActorLogging {

  // Merkle proofs are checked against our headers: recent ones come with chain updates, older ones are in db
  var blockchainOpt: Option[Blockchain] = None
  // Proofs for blocks which chain sync has not given us yet, these are checked again on a next chain update
  var unprovenResponses: Set[ElectrumClient.GetMerkleResponse] = Set.empty

  def headerAt(height: Int): Option[BlockHeader] = blockchainOpt.flatMap(_ getHeader height) orElse headerDb.getHeader(height)

  def onChain(blockchain1: Blockchain): Unit = {
    blockchainOpt = Some(blockchain1)
    unprovenResponses.foreach(self ! _)
    unprovenResponses = Set.empty
  }

  // A height which a server claims may be made up, so confirmations and timelocks are counted on a chain of validated headers
  // Until chain sync gives us such a chain a height is zero: nothing gets confirmed and no timelock ends
  def validatedTip(serverTip: BlockHeader): (Int, BlockHeader) = blockchainOpt.flatMap(_.bestchain.lastOption) match {
    case Some(index) => (index.height, index.header)
    case None => (0, serverTip)
  }

  context.system.eventStream.subscribe(channel = classOf[Blockchain], subscriber = self)

  client ! ElectrumClient.AddStatusListener(self)

  def receive: Receive = disconnected(Set.empty, Queue.empty, SortedMap.empty, Queue.empty)

  def disconnected(watches: Set[Watch], publishQueue: Queue[PublishAsap], block2tx: SortedMap[Long, Seq[Transaction]], getTxQueue: Queue[(GetTxWithMeta, ActorRef)]): Receive = withChecks {
    case blockchain1: Blockchain => onChain(blockchain1)
    case ElectrumClient.ElectrumReady(_, _, _) =>
      client ! ElectrumClient.HeaderSubscription(self)
    case ElectrumClient.HeaderSubscriptionResponse(_, header) =>
      watches.foreach(self ! _)
      publishQueue.foreach(self ! _)
      getTxQueue.foreach { case (msg, origin) => self.tell(msg, origin) }
      val (height, tip) = validatedTip(header)
      // A timelock may have ended while we were not connected, a tx which waited for that is published now and not on a next block
      val toPublish = block2tx.filterKeys(_ <= height)
      toPublish.values.flatten.foreach(publish)
      // A chain may have changed while we were not connected
      shallowProofs.foreach(self ! _)
      // Txs which are not seen yet are sent through this server too
      if (published.nonEmpty) planCheck
      context become running(height, tip, Set(), Map(), block2tx -- toPublish.keys)
    case CheckPublished => isCheckPlanned = false
    case watch: Watch => context become disconnected(watches + watch, publishQueue, block2tx, getTxQueue)
    case publish: PublishAsap => context become disconnected(watches, publishQueue :+ publish, block2tx, getTxQueue)
    case getTx: GetTxWithMeta => context become disconnected(watches, publishQueue, block2tx, getTxQueue :+ (getTx, sender))
  }

  def running(height: Int, tip: BlockHeader, watches: Set[Watch], scriptHashStatus: Map[ByteVector32, String], block2tx: SortedMap[Long, Seq[Transaction]]): Receive = withChecks {
    case blockchain1: Blockchain =>
      onChain(blockchain1)
      val (newheight, newtip) = validatedTip(tip)
      if (newheight != height || newtip != tip) {
        log.info(s"new tip: ${newtip.blockId} $newheight")
        watches collect {
          case watch: WatchConfirmed =>
            val scriptHash = computeScriptHash(watch.publicKeyScript)
            client ! ElectrumClient.GetScriptHashHistory(scriptHash)
        }
        val toPublish = block2tx.filterKeys(_ <= newheight)
        toPublish.values.flatten.foreach(publish)
        // Their blocks may be deep enough by now, or may not be in a chain anymore
        shallowProofs.foreach(self ! _)
        if (published.nonEmpty) planCheck
        context become running(newheight, newtip, watches, scriptHashStatus, block2tx -- toPublish.keys)
      }

    // Chain sync gets the same header, validates it and then gives us a new chain: a new tip is taken from there
    case _: ElectrumClient.HeaderSubscriptionResponse => ()

    case watch: Watch if watches.contains(watch) => ()

    case watch@WatchSpent(_, txid, outputIndex, publicKeyScript, _, _, _) =>
      val scriptHash = computeScriptHash(publicKeyScript)
      log.info(s"added watch-spent on output=$txid:$outputIndex scriptHash=$scriptHash")
      client ! ElectrumClient.ScriptHashSubscription(scriptHash, self)
      context.watch(watch.replyTo)
      context become running(height, tip, watches + watch, scriptHashStatus, block2tx)

    case watch@WatchConfirmed(_, txid, publicKeyScript, _, _) =>
      val scriptHash = computeScriptHash(publicKeyScript)
      log.info(s"added watch-confirmed on txid=$txid scriptHash=$scriptHash")
      client ! ElectrumClient.ScriptHashSubscription(scriptHash, self)
      context.watch(watch.replyTo)
      context become running(height, tip, watches + watch, scriptHashStatus, block2tx)

    case Terminated(actor) =>
      val watches1 = watches.filterNot(_.replyTo == actor)
      context become running(height, tip, watches1, scriptHashStatus, block2tx)

    case ElectrumClient.ScriptHashSubscriptionResponse(scriptHash, status) =>
      scriptHashStatus.get(scriptHash) match {
        case Some(s) if s == status => log.debug(s"already have status=$status for scriptHash=$scriptHash")
        case _ if status.isEmpty => log.info(s"empty status for scriptHash=$scriptHash")
        case _ =>
          log.info(s"new status=$status for scriptHash=$scriptHash")
          client ! ElectrumClient.GetScriptHashHistory(scriptHash)
      }
      context become running(height, tip, watches, scriptHashStatus + (scriptHash -> status), block2tx)

    case ElectrumClient.GetScriptHashHistoryResponse(_, history) =>
      // we retrieve the transaction before checking watches
      // NB: height=-1 means that the tx is unconfirmed and at least one of its inputs is also unconfirmed. we need to take them into consideration if we want to handle unconfirmed txes (which is the case for turbo channels)
      history.filter(_.height >= -1).foreach { item => client ! ElectrumClient.GetTransaction(item.txHash, Some(item)) }

    case ElectrumClient.GetTransactionResponse(tx, Some(item: ElectrumClient.TransactionHistoryItem)) =>
      // this is for WatchSpent/WatchSpentBasic
      val watchSpentTriggered = tx.txIn.zipWithIndex.flatMap { case (txIn, inputIndex) => watches.collect {
        case WatchSpent(channel, txid, pos, publicKeyScript, amount, event, _) if txid == txIn.outPoint.txid && pos == txIn.outPoint.index.toInt =>
          // NB: WatchSpent are permanent because we need to detect multiple spending of the funding tx
          // They are never cleaned up but it is not a big deal for now (1 channel == 1 watch)
          // A server can make up a spending tx, so its signatures must be valid for our output
          if (ElectrumWatcher.spendsOutput(tx, inputIndex, publicKeyScript, amount)) {
            log.info(s"output $txid:$pos spent by transaction ${tx.txid}")
            channel ! WatchEventSpent(event, tx)
          } else log.warning(s"ignoring transaction ${tx.txid}: it does not validly spend output $txid:$pos")
          None
      }}.flatten

      // this is for WatchConfirmed
      val watchConfirmedTriggered = watches.collect {
        case w@WatchConfirmed(channel, txid, _, minDepth, BITCOIN_FUNDING_DEPTHOK) if txid == tx.txid && minDepth == 0 =>
          // special case for mempool watches (min depth = 0)
          val (dummyHeight, dummyTxIndex) = ElectrumWatcher.makeDummyShortChannelId(txid)
          channel ! WatchEventConfirmed(BITCOIN_FUNDING_DEPTHOK, TxConfirmedAt(dummyHeight, tx), dummyTxIndex)
          Some(w)
        case WatchConfirmed(_, txid, _, minDepth, _) if txid == tx.txid && minDepth > 0 && item.height > 0 =>
          // min depth > 0 here
          val txheight = item.height
          val confirmations = height - txheight + 1
          log.info(s"txid=$txid was confirmed at height=$txheight and now has confirmations=$confirmations (currentHeight=$height)")
          if (confirmations >= minDepth) {
            // we need to get the tx position in the block
            client ! ElectrumClient.GetMerkle(txid, txheight, Some(tx))
          }
          None
      }.flatten

      // A proof tells if a tx which we publish, or another one which spends the same output, is in a block
      val ourTxs = published.map(_.tx) ++ delayedTxs(watches, block2tx)
      if (item.height > 0 && ourTxs.exists(ourTx => ourTx.txid == tx.txid || ElectrumWatcher.isConflict(ourTx, tx))) client ! ElectrumClient.GetMerkle(tx.txid, item.height, Some(tx))
      context become running(height, tip, watches -- watchSpentTriggered -- watchConfirmedTriggered, scriptHashStatus, block2tx)

    case response @ ElectrumClient.GetMerkleResponse(tx_hash, _, txheight, pos, Some(tx: Transaction)) => headerAt(txheight) match {
      case Some(header) if header.hashMerkleRoot == response.root =>
        val confirmations = height - txheight + 1
        val triggered = watches.collect {
          case w@WatchConfirmed(channel, txid, _, minDepth, event) if txid == tx_hash && confirmations >= minDepth =>
            log.info(s"txid=$txid had confirmations=$confirmations in block=$txheight pos=$pos")
            channel ! WatchEventConfirmed(event, TxConfirmedAt(txheight.toInt, tx), pos)
            w
        }

        // A block which is not deep enough may be replaced, and a tx of a peer may never get to a block after that: our txs wait until then
        val isDeep = confirmations >= LNParams.minDepthBlocks
        shallowProofs = if (isDeep) shallowProofs - response else shallowProofs + response
        val settled = if (isDeep) settledTxids(tx, delayedTxs(watches, block2tx)) else Set(tx.txid)
        published = published.filterNot(settled contains _.tx.txid)
        tellNotSeen

        val watches1 = watches.filterNot { case WatchConfirmed(_, _, _, _, BITCOIN_PARENT_TX_CONFIRMED(childTx)) => settled contains childTx.txid case _ => false }
        val block2tx1 = block2tx.mapValues(_.filterNot(settled contains _.txid)).filter { case (_, txs) => txs.nonEmpty }
        context become running(height, tip, watches1 -- triggered, scriptHashStatus, SortedMap(block2tx1.toSeq:_*))

      case Some(_) =>
        // The watch stays, its history and proof are asked for again on a next block
        log.warning(s"merkle proof for txid=$tx_hash does not match our header at height=$txheight")
        // Our txs which have waited for this one are sent again
        shallowProofs -= response
        if (published.nonEmpty) planCheck

      case None =>
        // A header which is older than our recent chain does not come with chain updates, so its chunk is asked for (as wallet does)
        val isOlderThanRecentChain = blockchainOpt.flatMap(_.bestchain.headOption).exists(txheight < _.height)
        if (isOlderThanRecentChain) chainSync ! ElectrumClient.GetHeaders(txheight / RETARGETING_PERIOD * RETARGETING_PERIOD, RETARGETING_PERIOD)
        unprovenResponses += response
    }

    case GetTxWithMeta(txid) => client ! ElectrumClient.GetTransaction(txid, Some(sender))

    case ElectrumClient.GetTransactionResponse(tx, Some(origin: ActorRef)) => origin ! GetTxWithMetaResponse(tx.txid, Some(tx), tip.time)

    case ElectrumClient.ServerError(ElectrumClient.GetTransaction(txid, Some(origin: ActorRef)), _) => origin ! GetTxWithMetaResponse(txid, None, tip.time)

    case PublishAsap(tx) =>
      // A timelock is checked with a height of a chain which we have here, since this is a height which ends a wait for a timelock:
      // a block count which others see is updated on its own, with it a tx could be taken as locked right after its timelock has ended
      val cltvTimeout = Scripts.cltvTimeout(tx)
      val csvTimeouts = Scripts.csvTimeouts(tx)
      if (csvTimeouts.nonEmpty) {
        // watcher supports txs with multiple csv-delayed inputs: we watch all delayed parents and try to publish every
        // time a parent's relative delays are satisfied, so we will eventually succeed.
        csvTimeouts.foreach { case (parentTxId, csvTimeout) =>
          log.info(s"txid=${tx.txid} has a relative timeout of $csvTimeout blocks, watching parentTxId=$parentTxId tx={}", tx)
          val parentPublicKeyScript = WatchConfirmed.extractPublicKeyScript(tx.txIn.find(_.outPoint.txid == parentTxId).get.witness)
          self ! WatchConfirmed(self, parentTxId, parentPublicKeyScript, minDepth = csvTimeout, BITCOIN_PARENT_TX_CONFIRMED(tx))
        }
      } else if (cltvTimeout > height) {
        log.info(s"delaying publication of txid=${tx.txid} until block=$cltvTimeout (curblock=$height)")
        val block2tx1 = block2tx.updated(cltvTimeout, block2tx.getOrElse(cltvTimeout, Seq.empty[Transaction]) :+ tx)
        context become running(height, tip, watches, scriptHashStatus, block2tx1)
      } else {
        publish(tx)
      }

    case WatchEventConfirmed(BITCOIN_PARENT_TX_CONFIRMED(tx), _, _) =>
      log.info(s"parent tx of txid=${tx.txid} has been confirmed")
      val cltvTimeout = Scripts.cltvTimeout(tx)
      if (cltvTimeout > height) {
        log.info(s"delaying publication of txid=${tx.txid} until block=$cltvTimeout (curblock=$height)")
        val block2tx1 = block2tx.updated(cltvTimeout, block2tx.getOrElse(cltvTimeout, Seq.empty) :+ tx)
        context become running(height, tip, watches, scriptHashStatus, block2tx1)
      } else {
        publish(tx)
      }

    case CheckPublished =>
      isCheckPlanned = false
      startChecks(height)

    case ElectrumClient.ElectrumDisconnected =>
      // we remember watches and keep track of tx that have not yet been published
      // txs which are published and not seen yet are kept too, these are sent again once we are connected
      context become disconnected(watches, Queue.empty, block2tx, Queue.empty)
  }

  // PUBLISHING

  def checkTiming: BroadcastCheck.Timing = BroadcastCheck.DEFAULT_TIMING

  // There is nothing to restart: txs of a check which has failed are checked again on a next block
  override val supervisorStrategy: SupervisorStrategy = OneForOneStrategy(loggingEnabled = false) { case _ => SupervisorStrategy.stop }

  // These are not known to be in a network yet: a server may say that a tx is sent and keep it, and a peer can take our money if a deadline is missed
  private var published: Vector[PublishedTx] = Vector.empty
  private var checks: Map[ActorRef, RunningCheck] = Map.empty
  private var isCheckPlanned: Boolean = false
  private var notSeenTxids: Set[ByteVector32] = Set.empty
  // Proofs of txs which are in a block that is not deep enough yet, these are checked again on each new block: a tx of a peer which takes an output that our tx takes may be among them
  private var shallowProofs: Set[ElectrumClient.GetMerkleResponse] = Set.empty

  // A tx of another one which takes the same output is in a block: there is no use to send these now, but that block may still be replaced
  private def contestedTxids: Set[ByteVector32] = shallowProofs.flatMap {
    case ElectrumClient.GetMerkleResponse(_, _, _, _, Some(rival: Transaction)) => settledTxids(rival, Nil) - rival.txid
    case _ => Set.empty[ByteVector32]
  }

  private def validatedHeight: Int = blockchainOpt.flatMap(_.bestchain.lastOption).map(_.height).getOrElse(0)

  // Checks go on while we are not connected: they have connections of their own
  private def withChecks(receive: Receive): Receive = checkReports orElse receive

  private def checkReports: Receive = {
    case BroadcastCheck.SentTo(txid, operator) =>
      published = published.map(sent => if (sent.tx.txid == txid) sent.copy(sentTo = sent.sentTo + operator) else sent)

    case BroadcastCheck.Result(txid, true, _) =>
      log.info(s"txid=$txid is seen by other servers")
      published = published.filterNot(_.tx.txid == txid)
      tellNotSeen

    case BroadcastCheck.Result(txid, false, errorOpt) =>
      log.warning(s"txid=$txid is not seen by other servers, error=$errorOpt")
      published = published.map(sent => if (sent.tx.txid == txid) sent.copy(isNotSeen = true) else sent)
      tellNotSeen

    case Terminated(check) if checks.contains(check) =>
      // A block has come while these txs were looked for, so it is time to send them again
      val isBlockMissed = validatedHeight > checks(check).height && published.exists(checks(check).txids contains _.tx.txid)
      if (isBlockMissed) planCheck
      checks -= check
  }

  def publish(tx: Transaction): Unit = {
    if (!published.exists(_.tx.txid == tx.txid)) published :+= PublishedTx(tx)
    planCheck
  }

  // A channel gives its txs one by one, so there is a short wait to have all of them checked together
  private def planCheck: Unit = if (!isCheckPlanned) {
    context.system.scheduler.scheduleOnce(100.millis, self, CheckPublished)(context.dispatcher)
    isCheckPlanned = true
  }

  private def startChecks(height: Int): Unit = {
    published = published.map(sent => if (sent.since == 0) sent.copy(since = height) else sent)
    val contested = contestedTxids
    val waiting = published.filterNot(sent => contested.contains(sent.tx.txid) || checks.values.exists(_.txids contains sent.tx.txid))
    val (again, first) = waiting.partition(_.isNotSeen)

    for ((txs, isNew) <- Seq(first -> true, again -> false) if txs.nonEmpty) {
      val (sentTo, timing, ec) = (txs.flatMap(_.sentTo).toSet, checkTiming, context.dispatcher)
      val check = context actorOf Props(new BroadcastCheck(txs.map(_.tx).toList, sentTo, isNew, toAll = true, client, timing)(ec))
      checks += check -> RunningCheck(txs.map(_.tx.txid).toSet, height)
      context watch check
    }
  }

  // These are not published yet: they wait for a block, or for a parent tx to be deep enough
  private def delayedTxs(watches: Set[Watch], block2tx: SortedMap[Long, Seq[Transaction]]): Iterable[Transaction] =
    block2tx.values.flatten ++ watches.collect { case WatchConfirmed(_, _, _, _, BITCOIN_PARENT_TX_CONFIRMED(childTx)) => childTx }

  // A block has this tx, so there is no need to publish it, now or later, or anything which spends the same outputs or depends on a tx which does
  private def settledTxids(mined: Transaction, delayed: Iterable[Transaction]): Set[ByteVector32] = {
    val ourTxs = published.map(_.tx) ++ delayed
    val conflicts = ourTxs.filter(ourTx => ElectrumWatcher.isConflict(ourTx, mined)).map(_.txid).toSet
    ElectrumWatcher.withDescendants(conflicts, ourTxs) + mined.txid
  }

  // It is normal for a tx to get to others in a while, so there is no alarm until a block comes
  private def tellNotSeen: Unit = {
    val txids = published.filter(sent => sent.isNotSeen && sent.since > 0 && validatedHeight > sent.since).map(_.tx.txid).toSet -- contestedTxids
    if (txids != notSeenTxids) context.system.eventStream publish ChannelTxsNotSeen(txids)
    notSeenTxids = txids
  }
}

object ElectrumWatcher {
  case object CheckPublished

  // A tx of a channel, `since` is a height at which it was published or zero if a height was not known then
  case class PublishedTx(tx: Transaction, sentTo: Set[String] = Set.empty, since: Int = 0, isNotSeen: Boolean = false)

  case class RunningCheck(txids: Set[ByteVector32], height: Int)

  // All txs of channels which are still not seen after a block, it is published each time this changes
  case class ChannelTxsNotSeen(txids: Set[ByteVector32])

  def isConflict(tx: Transaction, other: Transaction): Boolean = tx.txid != other.txid && tx.txIn.map(_.outPoint).exists(other.txIn.map(_.outPoint).contains)

  // Given txs and those of other ones which spend their outputs, directly or not: none of these can be confirmed without given ones
  @tailrec
  def withDescendants(txids: Set[ByteVector32], among: Iterable[Transaction]): Set[ByteVector32] = {
    val children = among.filter(_.txIn.exists(txids contains _.outPoint.txid)).map(_.txid)
    if (children forall txids.contains) txids else withDescendants(txids ++ children, among)
  }

  // Older Bitcoin Core says "Transaction already in block chain", newer says "Transaction outputs already in utxo set"
  def isInChain(errorMessage: String): Boolean = {
    val message = errorMessage.toLowerCase
    message.contains("already in block chain") || message.contains("already in utxo set")
  }

  // Consensus script rules: signatures and timelocks of a spend are checked, standardness rules are not
  val CONSENSUS_SCRIPT_FLAGS: Int = ScriptFlags.SCRIPT_VERIFY_P2SH | ScriptFlags.SCRIPT_VERIFY_DERSIG | ScriptFlags.SCRIPT_VERIFY_NULLDUMMY |
    ScriptFlags.SCRIPT_VERIFY_CHECKLOCKTIMEVERIFY | ScriptFlags.SCRIPT_VERIFY_CHECKSEQUENCEVERIFY | ScriptFlags.SCRIPT_VERIFY_WITNESS

  // A valid signature is needed all the same, but it may be encoded in a loose way: this was allowed before BIP66, so old mined txs may have it
  val LOOSE_SCRIPT_FLAGS: Int = ScriptFlags.SCRIPT_VERIFY_P2SH | ScriptFlags.SCRIPT_VERIFY_WITNESS

  def spendsOutput(tx: Transaction, inputIndex: Int, publicKeyScript: ByteVector, amount: Satoshi, scriptFlags: Int = CONSENSUS_SCRIPT_FLAGS): Boolean = Try {
    val txIn = tx.txIn(inputIndex)
    val runner = new Script.Runner(Script.Context(tx, inputIndex, amount), scriptFlags)
    runner.verifyScripts(txIn.signatureScript, publicKeyScript, txIn.witness)
  } getOrElse false

  // A (blockHeight, txIndex) tuple that is extracted from the input source
  def makeDummyShortChannelId(txid: ByteVector32): (Int, Int) = {
    val txIndex = txid.bits.sliceToInt(0, 16, signed = false)
    (0, txIndex)
  }
}
