package fr.acinq.eclair.blockchain.electrum.db.sqlite

import fr.acinq.bitcoin.{ByteVector32, Transaction}
import fr.acinq.eclair.blockchain.electrum.ElectrumClient.{GetMerkleResponse, TransactionHistoryItem}
import fr.acinq.eclair.blockchain.electrum.{ElectrumClient, ElectrumWallet, PersistentData, SentTx}
import fr.acinq.eclair.wire.ChannelCodecs._
import fr.acinq.eclair.wire.CommonCodecs._
import scodec.{Attempt, Codec, DecodeResult}
import scodec.bits.BitVector
import scodec.codecs._


object SqliteWalletDb {
  private val anyOpt = Option.empty[Any]

  val proofCodec = {
    (bytes32 withContext "txid") ::
      (listOfN(uint16, bytes32) withContext "merkle") ::
      (uint24 withContext "blockHeight") ::
      (uint24 withContext "pos") ::
      (provide(anyOpt) withContext "contextOpt")
  }.as[GetMerkleResponse]

  val overrideCodec: Codec[Map[ByteVector32, ByteVector32]] = Codec[Map[ByteVector32, ByteVector32]](
    (runtimeMap: Map[ByteVector32, ByteVector32]) => listOfN(uint16, bytes32 ~ bytes32).encode(runtimeMap.toList),
    (wire: BitVector) => listOfN(uint16, bytes32 ~ bytes32).decode(wire).map(_.map(_.toMap))
  )

  val statusCodec: Codec[Map[ByteVector32, String]] = Codec[Map[ByteVector32, String]](
    (runtimeMap: Map[ByteVector32, String]) => listOfN(uint16, bytes32 ~ cstring).encode(runtimeMap.toList),
    (wire: BitVector) => listOfN(uint16, bytes32 ~ cstring).decode(wire).map(_.map(_.toMap))
  )

  val transactionsCodec: Codec[Map[ByteVector32, Transaction]] = Codec[Map[ByteVector32, Transaction]](
    (runtimeMap: Map[ByteVector32, Transaction]) => listOfN(uint16, bytes32 ~ txCodec).encode(runtimeMap.toList),
    (wire: BitVector) => listOfN(uint16, bytes32 ~ txCodec).decode(wire).map(_.map(_.toMap))
  )

  val transactionHistoryItemCodec = {
    (int32 withContext "height") ::
      (bytes32 withContext "txHash")
  }.as[ElectrumClient.TransactionHistoryItem]

  val seqOfTransactionHistoryItemCodec = listOfN[TransactionHistoryItem](uint16, transactionHistoryItemCodec)

  val historyCodec: Codec[Map[ByteVector32, ElectrumWallet.TxHistoryItemList]] = Codec[Map[ByteVector32, ElectrumWallet.TxHistoryItemList]](
    (runtimeMap: Map[ByteVector32, ElectrumWallet.TxHistoryItemList]) => listOfN(uint16, bytes32 ~ seqOfTransactionHistoryItemCodec).encode(runtimeMap.toList),
    (wire: BitVector) => listOfN(uint16, bytes32 ~ seqOfTransactionHistoryItemCodec).decode(wire).map(_.map(_.toMap))
  )

  val proofsCodec: Codec[Map[ByteVector32, GetMerkleResponse]] = Codec[Map[ByteVector32, GetMerkleResponse]](
    (runtimeMap: Map[ByteVector32, GetMerkleResponse]) => listOfN(uint16, bytes32 ~ proofCodec).encode(runtimeMap.toList),
    (wire: BitVector) => listOfN(uint16, bytes32 ~ proofCodec).decode(wire).map(_.map(_.toMap))
  )

  val sentTxCodec: Codec[SentTx] = {
    (txCodec withContext "tx") ::
      (uint8 withContext "status") ::
      (listOfN(uint16, cstring).xmap[Set[String]](_.toSet, _.toList) withContext "sentTo")
  }.as[SentTx]

  // It was added later, so there is nothing to read in data which an older version has stored
  val sentTxsCodec: Codec[List[SentTx]] = Codec[List[SentTx]](
    (sentTxs: List[SentTx]) => listOfN(uint16, sentTxCodec).encode(sentTxs),
    (wire: BitVector) => if (wire.isEmpty) Attempt.successful(DecodeResult(Nil, wire)) else listOfN(uint16, sentTxCodec).decode(wire)
  )

  val persistentDataCodec: Codec[PersistentData] = {
      (int32 withContext "accountKeysCount") ::
      (int32 withContext "changeKeysCount") ::
      (statusCodec withContext "status") ::
      (transactionsCodec withContext "transactions") ::
      (overrideCodec withContext "overriddenPendingTxids") ::
      (historyCodec withContext "history") ::
      (proofsCodec withContext "proofs") ::
      (listOfN(uint16, txCodec) withContext "pendingTransactions") ::
      (listOfN(uint16, outPointCodec) withContext "excludedOutpoints") ::
      (sentTxsCodec withContext "sentTxs")
  }.as[PersistentData]
}
