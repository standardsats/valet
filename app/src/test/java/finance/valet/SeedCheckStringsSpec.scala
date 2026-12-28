package finance.valet

import java.nio.file.{Files, Path, Paths}
import javax.xml.parsers.DocumentBuilderFactory

import org.junit.Assert._
import org.junit.Test

import scala.collection.JavaConverters._

class SeedCheckStringsSpec {
  private val keys = Set("seed_confirm_title", "seed_confirm_word_hint", "seed_confirm_wrong", "seed_confirm_success")

  private lazy val resources: Path = {
    val fromModule = Paths.get("src/main/res")
    if (Files.isDirectory(fromModule)) fromModule else Paths.get("app").resolve(fromModule)
  }

  private def seedCheckStrings(directory: String): Map[String, String] = {
    val file = resources.resolve(directory).resolve("strings.xml").toFile
    val nodes = DocumentBuilderFactory.newInstance.newDocumentBuilder.parse(file).getElementsByTagName("string")
    val all = for (idx <- 0 until nodes.getLength) yield nodes.item(idx).getAttributes.getNamedItem("name").getNodeValue -> nodes.item(idx).getTextContent.trim
    all.filter { case (name, _) => keys contains name }.toMap
  }

  // Found on disk, so a language added later is checked too
  private def languages: Seq[String] = {
    val stream = Files.newDirectoryStream(resources, "values-*")
    try stream.asScala.filter(dir => Files.exists(dir resolve "strings.xml")).map(_.getFileName.toString).toList finally stream.close()
  }

  @Test
  def everyLanguageHasSeedCheckStrings(): Unit = {
    val english = seedCheckStrings("values")
    assertEquals(keys, english.keySet)
    assertTrue(languages.nonEmpty)

    for (language <- languages) {
      val translated = seedCheckStrings(language)
      assertEquals(language, keys, translated.keySet)
      for (key <- keys) assertNotEquals(s"$language $key is not translated", english(key), translated(key))
    }
  }

  @Test
  def wordHintShowsWordNumber(): Unit = for (language <- "values" +: languages) {
    val hint = seedCheckStrings(language)("seed_confirm_word_hint").format(7)
    assertTrue(s"$language: $hint", hint.contains("7") && !hint.contains("%"))
  }
}
