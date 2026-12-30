package finance.valet

import fr.acinq.bitcoin._
import fr.acinq.eclair.blockchain.electrum.SentTx
import fr.acinq.eclair.channel.{DATA_CLOSING, LocalCommitPublished, RevokedCommitPublished}
import org.junit.Assert._
import org.junit.Test
import scodec.bits.ByteVector

import java.nio.file.{Files, Path, Paths}
import javax.xml.parsers.DocumentBuilderFactory
import scala.collection.JavaConverters._

class SentTxStringsSpec {
  // Names of texts and how many values each of them has
  private val keys = Map("tx_state_checking" -> 0, "tx_state_not_seen" -> 0, "tx_state_seen" -> 0, "tx_send_again" -> 0, "tx_not_seen_explain" -> 1,
    "tx_not_seen_reason" -> 1, "tx_rejected_explain" -> 1, "ln_info_funding_cancelled" -> 0, "dialog_send_btc_paid_unseen" -> 1, "dialog_send_btc_pay_again" -> 0, "ln_info_tx_not_seen" -> 0)

  private lazy val resources: Path = {
    val fromModule = Paths.get("src/main/res")
    if (Files.isDirectory(fromModule)) fromModule else Paths.get("app").resolve(fromModule)
  }

  private def texts(directory: String): Map[String, String] = {
    val file = resources.resolve(directory).resolve("strings.xml").toFile
    val nodes = DocumentBuilderFactory.newInstance.newDocumentBuilder.parse(file).getElementsByTagName("string")
    val all = for (idx <- 0 until nodes.getLength) yield nodes.item(idx).getAttributes.getNamedItem("name").getNodeValue -> nodes.item(idx).getTextContent.trim
    all.filter { case (name, _) => keys contains name }.toMap
  }

  @Test
  def everyLanguageHasTexts(): Unit = {
    val stream = Files.newDirectoryStream(resources, "values-*")
    val languages = try stream.asScala.filter(dir => Files.exists(dir resolve "strings.xml")).map(_.getFileName.toString).toList finally stream.close()
    assertEquals(5, languages.size)
    val english = texts("values")

    for (language <- "values" :: languages) {
      val translated = texts(language)
      assertEquals(language, keys.keySet, translated.keySet)

      for ((key, count) <- keys) {
        if (language != "values") assertNotEquals(s"$language $key is not translated", english(key), translated(key))
        val shown = translated(key).format("VALUE")
        assertEquals(s"$language: $shown", count, "VALUE".r.findAllIn(shown).size)
        assertFalse(s"$language: $shown", shown.contains("%"))
      }
      // An explanation refers to a button by its name
      assertTrue(language, translated("tx_not_seen_explain") contains translated("tx_send_again"))
    }
  }

  @Test
  def onlyClaimsWhichPeerCanTakeAreUrgent(): Unit = {
    def tx(id: Int): Transaction = Transaction(2L, TxIn(OutPoint(ByteVector32.One, id), ByteVector.empty, 0L) :: Nil, Nil, 0L)
    val revoked = RevokedCommitPublished(tx(1), claimMainOutputTx = Some(tx(2)), mainPenaltyTx = Some(tx(3)), htlcPenaltyTxs = tx(4) :: Nil, claimHtlcDelayedPenaltyTxs = tx(5) :: Nil)
    val local = LocalCommitPublished(tx(6), claimMainDelayedOutputTx = Some(tx(7)), htlcSuccessTxs = tx(8) :: Nil, htlcTimeoutTxs = tx(9) :: Nil, claimHtlcDelayedTxs = tx(10) :: Nil)
    val closing = DATA_CLOSING(commitments = null, waitingSince = 0L, localCommitPublished = Some(local), revokedCommitPublished = revoked :: Nil)
    val urgent = (1 to 11).filter(id => ChanActivity.isUrgentTxNotSeen(closing, Set(tx(id).txid)))
    assertEquals(Vector(3, 4, 5, 8, 9), urgent.toVector)
    assertFalse(ChanActivity.isUrgentTxNotSeen(closing, Set.empty))
  }

  @Test
  def paymentToSameRecipientIsFoundUntilItIsSeen(): Unit = {
    def script(id: Int): ByteVector = Script.write(Script.pay2wpkh(Crypto.PrivateKey(ByteVector32(ByteVector.fill(32)(id))).publicKey))
    def sent(id: Int, status: Int): SentTx = SentTx(Transaction(2L, TxIn(OutPoint(ByteVector32.One, id), ByteVector.empty, 0L) :: Nil, TxOut(Satoshi(1000L), script(id)) :: TxOut(Satoshi(500L), script(9)) :: Nil, 0L), status)
    val (checking, notSeen, seen) = (sent(1, SentTx.CHECKING), sent(2, SentTx.NOT_SEEN), sent(3, SentTx.SEEN))
    val all = checking :: notSeen :: seen :: Nil

    assertEquals(checking :: Nil, HubActivity.unseenPaymentsTo(Set(script(1)), all))
    assertEquals(notSeen :: Nil, HubActivity.unseenPaymentsTo(Set(script(2), script(5)), all))
    assertEquals(Nil, HubActivity.unseenPaymentsTo(Set(script(3)), all))
    assertEquals(Nil, HubActivity.unseenPaymentsTo(Set(script(4)), all))
  }
}
