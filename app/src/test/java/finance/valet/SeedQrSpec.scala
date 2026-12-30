package finance.valet

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import java.util.Collections

import com.google.zxing.common.HybridBinarizer
import com.google.zxing.qrcode.QRCodeWriter
import com.google.zxing.{BarcodeFormat, BinaryBitmap, DecodeHintType, MultiFormatReader, RGBLuminanceSource, Result, ResultMetadataType}
import finance.valet.utils.SeedQr
import org.junit.Assert._
import org.junit.Test

import scala.collection.JavaConverters._

class SeedQrSpec {
  private lazy val wordList: Seq[String] = {
    val asset = "src/main/assets/bip39_english_wordlist.txt"
    val candidates: Seq[Path] = Seq(Paths.get(asset), Paths.get("app").resolve(asset))
    Files.readAllLines(candidates.find(Files.exists(_)).get, StandardCharsets.UTF_8).asScala.toList
  }

  // All 12-word vectors from SeedQR specification, compact ones cover NUL, LF, CR and CRLF bytes
  private val vectors = Seq(
    ("forum undo fragile fade shy sign arrest garment culture tube off merit",
      "073318950739065415961602009907670428187212261116", "5bbd9d71a8ec7990831aff359d426545"),
    ("good battle boil exact add seed angle hurry success glad carbon whisper",
      "080301540200062600251559007008931730078802752004", "6462686427203385c2337dd84c5089fd"),
    ("approve fruit lens brass ring actual stool coin doll boss strong rate",
      "008607501025021714880023171503630517020917211425", "0acbba008d9ba005f5996b40a3475cd9"),
    ("dignity utility vacant shiver thought canoe feel multiply item youth actor coyote",
      "049619221923158517990268067811630950204300210397", "3e1e0bc1e31e0e4315348b76dfec0a98"),
    ("corn voice scrap arrow original diamond trial property benefit choose junk lock",
      "038719631547010112530489185713790169032209701051", "307eaf058659ca7a7a0d63152509e541"),
    ("vocal tray giggle tool duck letter category pattern train magnet excite swamp",
      "196218530783182905421028028912901848107106301753", "f55cf587f2543d01090d0ae710bd3b6d")
  ).map { case (phrase, digits, hex) => (phrase.split(" ").toList, digits, bytes(hex)) }

  private val standard24Words = "011513251154012711900771041507421289190620080870026613431420201617920614089619290300152408010643"

  private def bytes(hex: String): Array[Byte] = hex.grouped(2).map(Integer.parseInt(_, 16).toByte).toArray

  private def binaryText(content: Array[Byte]): String = new String(content, StandardCharsets.ISO_8859_1)

  // Draws a QR and reads it back the way scanner does
  private def scan(content: String): Result = {
    val matrix = new QRCodeWriter().encode(content, BarcodeFormat.QR_CODE, 200, 200)
    val pixels = for (y <- 0 until matrix.getHeight; x <- 0 until matrix.getWidth) yield if (matrix.get(x, y)) 0xFF000000 else 0xFFFFFFFF
    val source = new RGBLuminanceSource(matrix.getWidth, matrix.getHeight, pixels.toArray)

    val hints = new java.util.HashMap[DecodeHintType, AnyRef]
    hints.put(DecodeHintType.TRY_HARDER, java.lang.Boolean.TRUE)
    hints.put(DecodeHintType.POSSIBLE_FORMATS, Collections.singletonList(BarcodeFormat.QR_CODE))
    new MultiFormatReader().decode(new BinaryBitmap(new HybridBinarizer(source)), hints)
  }

  private def assertInvalid(content: String): Unit =
    assertEquals(content, Left(SeedQr.Invalid), SeedQr.decode(scan(content), wordList))

  @Test
  def readsStandardSeedQr(): Unit = for ((phrase, digits, _) <- vectors)
    assertEquals(Right(phrase), SeedQr.decode(scan(digits), wordList))

  @Test
  def readsCompactSeedQr(): Unit = for ((phrase, _, entropy) <- vectors)
    assertEquals(Right(phrase), SeedQr.decode(scan(binaryText(entropy)), wordList))

  @Test
  def readsStandardSeedQrMadeInByteMode(): Unit = {
    val (phrase, digits, _) = vectors.head
    val result = new Result(digits, null, null, BarcodeFormat.QR_CODE)
    result.putMetadata(ResultMetadataType.BYTE_SEGMENTS, Collections.singletonList(digits.getBytes(StandardCharsets.US_ASCII)))
    assertEquals(Right(phrase), SeedQr.decode(result, wordList))
  }

  @Test
  def rejects24Words(): Unit = {
    val compact24Words = bytes("0e74b64107f94cc0ccfae6a13dcbec3662154fec67e0e00999c07892597d190a")
    assertEquals(Left(SeedQr.UnsupportedLength), SeedQr.decode(scan(standard24Words), wordList))
    assertEquals(Left(SeedQr.UnsupportedLength), SeedQr.decode(scan(binaryText(compact24Words)), wordList))
  }

  @Test
  def rejectsBrokenStandardSeedQr(): Unit = {
    val digits = vectors.head._2
    // Last word changed, so checksum does not match
    assertInvalid(digits.dropRight(4) + "1117")
    // There are 2048 words, numbered from zero
    assertInvalid("2048" + digits.drop(4))
    assertInvalid(digits.dropRight(1))
    assertInvalid(digits + "0")
  }

  @Test
  def rejectsOtherContent(): Unit = {
    val entropy = vectors.head._3
    assertInvalid(binaryText(entropy.dropRight(1)))
    assertInvalid(binaryText(entropy :+ 1.toByte))
    assertInvalid("bitcoin:bc1qxy2kgdygjrsqtzq2n0yrf2493p83kkfjhx0wlh")
    assertInvalid(vectors.head._1.mkString(" "))
    assertInvalid("HELLO WORLD")
  }

  @Test
  def rejects16CharacterText(): Unit = {
    assertInvalid("https://foo.bar/")
    assertInvalid("a1b2-c3d4-e5f6-g")
  }

  @Test
  def rejects16BytesMixedWithOtherSegments(): Unit = {
    val result = new Result("https://foo.bar/12345678", null, null, BarcodeFormat.QR_CODE)
    result.putMetadata(ResultMetadataType.BYTE_SEGMENTS, Collections.singletonList("https://foo.bar/".getBytes(StandardCharsets.US_ASCII)))
    assertEquals(Left(SeedQr.Invalid), SeedQr.decode(result, wordList))
  }

  @Test
  def clearsScannedBytes(): Unit = {
    val result = scan(binaryText(vectors.head._3))
    val segments = result.getResultMetadata.get(ResultMetadataType.BYTE_SEGMENTS).asInstanceOf[java.util.List[Array[Byte]]].asScala.toList
    assertTrue(segments.flatten.exists(_ != 0) && result.getRawBytes.exists(_ != 0))

    assertTrue(SeedQr.decode(result, wordList).isRight)
    assertTrue(segments.flatten.forall(_ == 0) && result.getRawBytes.forall(_ == 0))
  }
}
