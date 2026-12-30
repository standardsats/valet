package fr.acinq.eclair.blockchain.electrum

import akka.actor.ActorRef
import akka.pattern.ask
import fr.acinq.bitcoin.{ByteVector32, OP_PUSHDATA, OP_RETURN, OutPoint, Satoshi, Script, Transaction, TxIn, TxOut}
import fr.acinq.eclair.blockchain.BroadcastResult
import fr.acinq.eclair.blockchain.BroadcastResult.{NotSent, Sent}
import fr.acinq.eclair.blockchain.EclairWallet
import fr.acinq.eclair.blockchain.EclairWallet._
import fr.acinq.eclair.blockchain.electrum.ElectrumClient.BroadcastTransaction
import fr.acinq.eclair.blockchain.electrum.ElectrumWallet._
import fr.acinq.eclair.blockchain.electrum.db.CompleteChainWalletInfo
import fr.acinq.eclair.blockchain.fee.FeeratePerKw
import scodec.bits.ByteVector

import scala.concurrent.Future
import scala.util.Try


case class ElectrumEclairWallet(walletRef: ActorRef, ewt: ElectrumWalletType, info: CompleteChainWalletInfo) extends EclairWallet {

  import immortan.LNParams.{ec, logBag, timeout}

  type GenerateTxResponseTry = Try[GenerateTxResponse]

  private def emptyUtxo(pubKeyScript: ByteVector): TxOut = TxOut(Satoshi(0L), pubKeyScript)

  override def getData: Future[GetDataResponse] = (walletRef ? GetData).mapTo[GetDataResponse]

  override def getReceiveAddresses: Future[GetCurrentReceiveAddressesResponse] = (walletRef ? GetCurrentReceiveAddresses).mapTo[GetCurrentReceiveAddressesResponse]

  override def makeFundingTx(pubkeyScript: ByteVector, amount: Satoshi, feeRatePerKw: FeeratePerKw): Future[GenerateTxResponse] = {
    val completeTx = CompleteTransaction(pubKeyScriptToAmount = Map(pubkeyScript -> amount), feeRatePerKw, sequenceFlag = TxIn.SEQUENCE_FINAL)
    val sendAll = SendAll(pubkeyScript, pubKeyScriptToAmount = Map.empty, feeRatePerKw, sequenceFlag = TxIn.SEQUENCE_FINAL, fromOutpoints = Set.empty)

    getData.flatMap { response =>
      val command = if (response.data.balance == amount) sendAll else completeTx
      (walletRef ? command).mapTo[GenerateTxResponseTry].map(_.get)
    }
  }

  override def broadcast(tx: Transaction): Future[Boolean] = {
    broadcastDetailed(tx).map(_.isAccepted)
  }

  override def broadcastDetailed(tx: Transaction): Future[BroadcastResult] = {
    walletRef ? BroadcastTransaction(tx) map {
      case ElectrumClient.BroadcastTransactionResponse(_, None) => Sent
      case res: ElectrumClient.BroadcastTransactionResponse if res.error.exists(error => BroadcastCheck.isTaken(error.message)) => Sent
      case ElectrumClient.BroadcastTransactionResponse(_, Some(NOT_CONNECTED)) => NotSent

      case res: ElectrumClient.BroadcastTransactionResponse if res.error.isDefined =>
        val outcome = BroadcastResult.fromError(res.error.get)
        outcome match {
          case rejected: BroadcastResult.ExplicitRejected => logBag.put(s"chain-broadcast-fail ${tx.txid}", rejected.rawReason)
          case _ =>
        }
        outcome

      case ElectrumClient.ServerError(_: ElectrumClient.BroadcastTransaction, error) =>
        val outcome = BroadcastResult.fromError(error)
        outcome match {
          case rejected: BroadcastResult.ExplicitRejected => logBag.put(s"chain-broadcast-fail ${tx.txid}", rejected.rawReason)
          case _ =>
        }
        outcome

      case unexpected =>
        BroadcastResult.UnknownOutcome(BroadcastResult.UnknownKind.UnexpectedResponse, Some(unexpected.getClass.getSimpleName))
    } recover {
      case t: Throwable => BroadcastResult.fromThrowable(t)
    }
  }

  override def sendPreimageBroadcast(preimages: Set[ByteVector32], pubKeyScript: ByteVector, feeRatePerKw: FeeratePerKw): Future[GenerateTxResponse] = {
    val preimageTxOuts = preimages.toList.map(_.bytes).map(OP_PUSHDATA.apply).grouped(2).map(OP_RETURN :: _).map(Script.write).map(emptyUtxo).toList
    val sendAll = SendAll(pubKeyScript, pubKeyScriptToAmount = Map.empty, feeRatePerKw, OPT_IN_FULL_RBF, fromOutpoints = Set.empty, preimageTxOuts)
    (walletRef ? sendAll).mapTo[GenerateTxResponseTry].map(_.get)
  }

  override def makeBatchTx(scriptToAmount: Map[ByteVector, Satoshi], feeRatePerKw: FeeratePerKw): Future[GenerateTxResponse] = {
    val completeTx = CompleteTransaction(scriptToAmount, feeRatePerKw, OPT_IN_FULL_RBF)
    (walletRef ? completeTx).mapTo[GenerateTxResponseTry].map(_.get)
  }

  override def makeTx(pubKeyScript: ByteVector, amount: Satoshi, prevScriptToAmount: Map[ByteVector, Satoshi], feeRatePerKw: FeeratePerKw): Future[GenerateTxResponse] = {
    val sendAll = SendAll(pubKeyScript, prevScriptToAmount, feeRatePerKw, OPT_IN_FULL_RBF, fromOutpoints = Set.empty)

    getData.map(_.data.balance == prevScriptToAmount.values.sum + amount).flatMap {
      case false => makeBatchTx(prevScriptToAmount.updated(pubKeyScript, amount), feeRatePerKw)
      case true => (walletRef ? sendAll).mapTo[GenerateTxResponseTry].map(_.get)
    }
  }

  override def makeCPFP(fromOutpoints: Set[OutPoint], pubKeyScript: ByteVector, feeRatePerKw: FeeratePerKw): Future[GenerateTxResponse] = {
    val cpfp = SendAll(pubKeyScript, pubKeyScriptToAmount = Map.empty, feeRatePerKw, OPT_IN_FULL_RBF, fromOutpoints)
    (walletRef ? cpfp).mapTo[GenerateTxResponseTry].map(_.get)
  }

  override def makeRBFBump(tx: Transaction, feeRatePerKw: FeeratePerKw): Future[RBFResponse] = {
    val rbfBump = RBFBump(tx, feeRatePerKw, OPT_IN_FULL_RBF)
    (walletRef ? rbfBump).mapTo[RBFResponse]
  }

  override def makeRBFReroute(tx: Transaction, feeRatePerKw: FeeratePerKw, pubKeyScript: ByteVector): Future[RBFResponse] = {
    val rbfReroute = RBFReroute(tx, feeRatePerKw, pubKeyScript, OPT_IN_FULL_RBF)
    (walletRef ? rbfReroute).mapTo[RBFResponse]
  }

  override def provideExcludedOutpoints(excludedOutPoints: List[OutPoint] = Nil): Unit = walletRef ! ProvideExcludedOutPoints(excludedOutPoints)

  override def doubleSpent(tx: Transaction): Future[IsDoubleSpentResponse] = (walletRef ? tx).mapTo[IsDoubleSpentResponse]

  override def hasFingerprint: Boolean = info.core.masterFingerprint.nonEmpty

  override def isBuiltIn: Boolean = isSigning && info.core.walletType == BIP84

  override def isSigning: Boolean = ewt.secrets.nonEmpty
}
