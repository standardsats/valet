package finance.valet.utils

import java.util.Arrays

import com.google.zxing.{Result, ResultMetadataType}
import fr.acinq.bitcoin.MnemonicCode
import scodec.bits.ByteVector

import scala.collection.JavaConverters._
import scala.util.Try

// Reads a 12-word BIP39 phrase from a scanned SeedQR or CompactSeedQR, import only.
// See https://github.com/SeedSigner/seedsigner/blob/dev/docs/seed_qr/README.md
object SeedQr {
  // Failures never carry the scanned payload: error texts and stack traces can be shared by the user
  sealed trait Failure
  case object Invalid extends Failure
  case object UnsupportedLength extends Failure

  private[this] val standard12Words = "[0-9]{48}"
  private[this] val standard24Words = "[0-9]{96}"
  private[this] val compact12Words = 16
  private[this] val compact24Words = 32

  // Clears the byte arrays held by a given result, so it can be decoded only once
  def decode(result: Result, wordList: Seq[String]): Either[Failure, List[String]] = {
    val text = Option(result.getText).getOrElse(new String)
    val segments = byteSegments(result)

    try {
      if (text matches standard12Words) fromWordNumbers(text, wordList)
      else if (text matches standard24Words) Left(UnsupportedLength)
      else segments match {
        // Text of a binary QR is garbled by charset guessing, but it is never longer than the bytes it was made from.
        // If it is then QR has other segments, too, and is not a SeedQR.
        case Seq(entropy) if text.length > entropy.length => Left(Invalid)
        // There is no checksum, so any 16-character text would become a phrase. Random entropy looks like a text once in 7 million cases.
        case Seq(entropy) if entropy.forall(isPrintable) => Left(Invalid)
        case Seq(entropy) if entropy.length == compact12Words => Right(MnemonicCode.toMnemonics(ByteVector.view(entropy), wordList))
        case Seq(entropy) if entropy.length == compact24Words => Left(UnsupportedLength)
        case _ => Left(Invalid)
      }
    } finally {
      segments.foreach(bytes => Arrays.fill(bytes, 0.toByte))
      Option(result.getRawBytes).foreach(bytes => Arrays.fill(bytes, 0.toByte))
    }
  }

  private def isPrintable(byte: Byte): Boolean = byte >= ' ' && byte <= '~'

  private def fromWordNumbers(digits: String, wordList: Seq[String]): Either[Failure, List[String]] = {
    val numbers = digits.grouped(4).map(_.toInt).toList
    if (numbers.exists(_ >= wordList.size)) Left(Invalid) else {
      val words = numbers.map(wordList.apply)
      val isValid = Try(MnemonicCode.validate(words, wordList)).isSuccess
      if (isValid) Right(words) else Left(Invalid)
    }
  }

  private def byteSegments(result: Result): Seq[Array[Byte]] = {
    val segments = Option(result.getResultMetadata).flatMap(meta => Option(meta get ResultMetadataType.BYTE_SEGMENTS))
    segments.map(_.asInstanceOf[java.util.List[Array[Byte]]].asScala.toList).getOrElse(Nil)
  }
}
