package immortan.utils

import fr.acinq.bitcoin.Crypto.PublicKey
import fr.acinq.bitcoin.{BtcAmount, Satoshi, SatoshiLong}
import fr.acinq.eclair._
import fr.acinq.eclair.payment.Bolt11Invoice
import fr.acinq.eclair.router.Graph.GraphStructure
import fr.acinq.eclair.router.RouteCalculation
import fr.acinq.eclair.wire.NodeAddress
import immortan.crypto.Tools.trimmed
import immortan.utils.InputParser._
import immortan.utils.uri.Uri
import immortan.{LNParams, RemoteNodeInfo}
import scodec.bits.ByteVector

import scala.collection.JavaConverters._
import scala.util.matching.{Regex, UnanchoredRegex}
import scala.util.parsing.combinator.RegexParsers
import scala.util.{Failure, Success, Try}


object InputParser {
  var value: Any = new String
  case object DoNotEraseRecordedValue
  type Checker = PartialFunction[Any, Any]

  def checkAndMaybeErase(fun: Checker): Unit = fun(value) match {
    case DoNotEraseRecordedValue => // Do nothing, value is retained
    case _ => value = null // Erase recorded value
  }

  private[this] val prefixes = Bolt11Invoice.prefixesLongestFirst mkString "|"

  private[this] val lnUrl = "(?im).*?(lnurl)([0-9]+[a-z0-9]+)".r.unanchored

  private[this] val shortNodeLink = "([a-fA-F0-9]{66})@([a-zA-Z0-9:.\\-_]+)".r.unanchored

  val nodeLink: UnanchoredRegex = "([a-fA-F0-9]{66})@([a-zA-Z0-9:.\\-_]+):([0-9]+)".r.unanchored

  val lnPayReq: UnanchoredRegex = s"(?im).*?($prefixes)([0-9]{1,}[a-z0-9]+){1}".r.unanchored

  val identifier: Regex = "(?i)^[a-z0-9][a-z0-9._%+-]*@[a-z0-9]([a-z0-9-]{0,61}[a-z0-9])?(\\.[a-z0-9]([a-z0-9-]{0,61}[a-z0-9])?)+$".r

  val lightning: String = "lightning:"

  val bitcoin: String = "bitcoin:"

  def recordValue(raw: String): Unit = value = parse(raw)

  private[this] val maxInputLength = 4096

  private def parseUnsafe(rawInput: String): Any = {
    require(rawInput.length <= maxInputLength, "Input is too long")

    rawInput match {
      case lnUrl(prefix, data) => LNUrl.fromBech32(s"$prefix$data")
      case nodeLink(key, host, port) => RemoteNodeInfo(PublicKey.fromBin(ByteVector fromValidHex key), NodeAddress.fromParts(host, port.toInt), host)
      case shortNodeLink(key, host) => RemoteNodeInfo(PublicKey.fromBin(ByteVector fromValidHex key), NodeAddress.fromParts(host, port = 9735), host)

      case _ =>
        val withoutSlashes = PaymentRequestExt.removePrefix(rawInput)
        val isLightningInvoice = lnPayReq.findFirstMatchIn(rawInput).isDefined
        val isIdentifier = identifier.findFirstMatchIn(withoutSlashes).isDefined
        val addressToAmount = MultiAddressParser.parseAll(MultiAddressParser.parse, rawInput)

        if (isIdentifier) LNUrl.fromIdentifier(withoutSlashes)
        else if (isLightningInvoice) PaymentRequestExt.fromUri(withoutSlashes.toLowerCase)
        else addressToAmount getOrElse BitcoinUri.fromRaw(s"$bitcoin$withoutSlashes")
    }
  }

  def parse(rawInput: String): Any = {
    val normalized = Option(rawInput).map(_.trim).getOrElse("")
    Try(parseUnsafe(normalized)) recover {
      case _: Throwable =>
        val hint = if (normalized.toLowerCase.contains("lnurl")) "The Lightning URL (LNURL) address could not be resolved or is malformed."
        else if (normalized.toLowerCase.contains("lightning:") || normalized.toLowerCase.contains("lnbc")) "The Lightning invoice appears to be invalid or corrupted."
        else "The scanned data does not appear to be a valid Lightning address, Bitcoin address, or Lightning invoice."
        throw new RuntimeException(hint)
    } get
  }
}

object PaymentRequestExt {
  def removePrefix(raw: String): String = {
    val trimmed = raw.trim
    val lower = trimmed.toLowerCase
    val prefix = if (lower.startsWith(lightning)) lightning else if (lower.startsWith(bitcoin)) bitcoin else ""
    if (prefix.isEmpty) trimmed else trimmed.substring(prefix.length).stripPrefix("//").trim
  }

  def withoutSlashes(prefix: String, uri: Uri): String = prefix + removePrefix(uri.toString)

  def fromUri(invoiceWithoutSlashes: String): PaymentRequestExt = {
    val lnPayReq(invoicePrefix, invoiceData) = invoiceWithoutSlashes
    val pr = Bolt11Invoice.fromString(s"$invoicePrefix$invoiceData")
    val uri = Try(Uri parse s"$lightning//$invoiceWithoutSlashes")
    PaymentRequestExt(uri, pr, s"$invoicePrefix$invoiceData")
  }

  def from(pr: Bolt11Invoice): PaymentRequestExt = {
    val noUri: Try[Uri] = Failure(new RuntimeException)
    PaymentRequestExt(noUri, pr, pr.toString)
  }

  // Splits come from a link which anyone could have made, what is left to pay is an amount of an invoice minus splits
  // A split which is not positive, or splits whose sum wraps around, would make a wallet offer to pay more than an invoice asks for
  def hasSplitIssue(amountOpt: Option[MilliSatoshi], splits: List[MilliSatoshi]): Boolean = amountOpt match {
    case Some(amount) => splits.exists(_ < 1L.msat) || splits.map(BigInt apply _.toLong).sum + LNParams.minPayment.toLong > amount.toLong
    case None => splits.nonEmpty
  }
}

case class PaymentRequestExt(uri: Try[Uri], pr: Bolt11Invoice, raw: String) {
  def isEnough(collected: MilliSatoshi): Boolean = pr.amountOpt.exists(requested => collected >= requested)
  def withNewSplit(anotherPart: MilliSatoshi): String = s"$lightning$raw?splits=" + (anotherPart :: splits).map(_.toLong).mkString(",")
  lazy val extraEdges: Set[GraphStructure.GraphEdge] = RouteCalculation.makeExtraEdges(pr.routingInfo, pr.nodeId)

  // Splits which can not be read are not the same as no splits: others have paid something by then, so a wallet does not offer to pay a whole invoice by such a link
  // A list of splits which can be read in more than one way is not read at all: it is given once, and each of its parts is a number
  val splitsTry: Try[List[MilliSatoshi]] = Try(uri.toOption.toList.flatMap(_.getQueryParameters("splits").asScala) match {
    case Nil => Nil
    case list :: Nil => list.split(",", -1).toList.map(_.toLong) map MilliSatoshi.apply
    case _ => throw new RuntimeException("Splits are given more than once")
  })
  val splits: List[MilliSatoshi] = splitsTry.getOrElse(Nil)
  val hasSplitIssue: Boolean = splitsTry.isFailure || PaymentRequestExt.hasSplitIssue(pr.amountOpt, splits)
  val splitLeftover: MilliSatoshi = pr.amountOpt.map(_ - splits.sum).getOrElse(0L.msat)

  val descriptionOpt: Option[String] = pr.description.left.toOption.map(trimmed).filter(_.nonEmpty)
  val brDescription: String = descriptionOpt.map(desc => s"<br><br>$desc").getOrElse(new String)
}

object BitcoinUri {
  def fromRaw(raw: String): BitcoinUri = {
    val dataWithoutPrefix = PaymentRequestExt.removePrefix(raw)
    val uri = Uri.parse(s"$bitcoin//$dataWithoutPrefix")
    BitcoinUri(Success(uri), uri.getHost)
  }
}

case class BitcoinUri(uri: Try[Uri], address: String) {
  val amount: Option[MilliSatoshi] = uri.map(_ getQueryParameter "amount").map(BigDecimal.apply).map(Denomination.btcBigDecimal2MSat).toOption
  val prExt: Option[PaymentRequestExt] = uri.map(_ getQueryParameter "lightning").map(PaymentRequestExt.fromUri).toOption
  val message: Option[String] = uri.map(_ getQueryParameter "message").map(trimmed).filter(_.nonEmpty).toOption
  val label: Option[String] = uri.map(_ getQueryParameter "label").map(trimmed).filter(_.nonEmpty).toOption
}

object MultiAddressParser extends RegexParsers {

  type AddressToAmountItem = (String, Satoshi)

  case class AddressToAmount(values: Seq[AddressToAmountItem] = Nil)

  private[this] val longSat = "[0-9,]+".r ^^ (_.replace(",", "").toLong.sat)

  private[this] val decimalSat = "[0-9]*\\.[0-9]+".r ^^ (raw => (BigDecimal(raw) * BtcAmount.Coin).toLong.sat)

  private[this] val item = "\\w+".r ~ (decimalSat | longSat) ^^ { case address ~ sat => address -> sat }

  private[this] val separator = opt(";")

  val parse: Parser[AddressToAmount] = repsep(item, separator).map(AddressToAmount)
}
