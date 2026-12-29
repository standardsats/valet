package immortan

import fr.acinq.bitcoin.{Block, ByteVector32, Crypto}
import fr.acinq.eclair._
import fr.acinq.eclair.payment.Bolt11Invoice
import immortan.utils.{InputParser, PaymentRequestExt}
import org.junit.Assert.{assertEquals, assertFalse, assertTrue}
import org.junit.Test

class SplitLinkSpec {
  val amount: Option[MilliSatoshi] = Some(MilliSatoshi(1000000L))

  def issue(splits: Long*): Boolean = PaymentRequestExt.hasSplitIssue(amount, splits.map(MilliSatoshi.apply).toList)

  @Test
  def partsOfAmountAreFine: Unit = {
    assertFalse(issue())
    assertFalse(issue(400000L))
    assertFalse(issue(400000L, 300000L, 299000L))
    // Others have paid so much that less than a minimal payment is left
    assertTrue(issue(400000L, 300000L, 299001L))
    assertTrue(issue(1000000L))
    // There is nothing to split when an invoice has no amount
    assertTrue(PaymentRequestExt.hasSplitIssue(None, MilliSatoshi(400000L) :: Nil))
    assertFalse(PaymentRequestExt.hasSplitIssue(None, Nil))
  }

  @Test
  def negativeSplitIsNotAccepted: Unit = {
    // What is left to pay is an amount of an invoice minus splits: this split would make a wallet offer to pay 1000 times more than an invoice asks for
    assertTrue(issue(-999000000L))
    assertTrue(issue(400000L, -400000L))
    assertTrue(issue(0L))
  }

  @Test
  def overflowOfSplitsIsNotAccepted: Unit = {
    // A sum of these two is -999000000 once it wraps around
    assertTrue(issue(Long.MaxValue, Long.MaxValue - 998999998L))
    assertTrue(issue(Long.MaxValue))
  }

  @Test
  def splitsWhichCanNotBeReadAreNotAccepted: Unit = {
    val key = Crypto.PrivateKey(ByteVector32.One)
    val invoice = Bolt11Invoice(Block.LivenetGenesisBlock.hash, amount, Crypto.sha256(ByteVector32.One), ByteVector32.One, key, "invoice", LNParams.incomingFinalCltvExpiry, extraHops = Nil)
    def parsed(query: String): PaymentRequestExt = InputParser.parse(s"lightning:${invoice.toString}$query").asInstanceOf[PaymentRequestExt]

    assertEquals(List(MilliSatoshi(400000L), MilliSatoshi(300000L)), parsed("?splits=400000,300000").splits)
    assertEquals(MilliSatoshi(300000L), parsed("?splits=400000,300000").splitLeftover)
    assertFalse(parsed("?splits=400000,300000").hasSplitIssue)

    // A link without splits is a link to a whole invoice
    for (query <- List("", "?other=1")) {
      assertFalse(parsed(query).hasSplitIssue)
      assertEquals(Nil, parsed(query).splits)
    }

    // Others have paid something here, but it is not known how much: a wallet which takes this for a link without splits offers to pay a whole invoice
    for (query <- List("?splits=400000,abc", "?splits=", "?splits=400000,,300000", "?splits=400000;300000", "?splits=9223372036854775808", "?splits=0.4")) {
      assertTrue(query, parsed(query).hasSplitIssue)
    }

    // A list which ends with a comma has a part which is not there, a list which is given twice can be read in two ways
    for (query <- List("?splits=400000,", "?splits=,", "?splits=,400000", "?splits", "?splits=400000&splits=300000", "?splits=400000&other=1&splits=")) {
      assertTrue(query, parsed(query).hasSplitIssue)
    }

    assertFalse(parsed("?other=1&splits=400000").hasSplitIssue)
  }
}
