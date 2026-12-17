package finance.valet

import org.junit.Assert._
import org.junit.Test

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}

class SettingsVersionTitleSpec {
  @Test
  def formatIncludesShortCommitForCleanSource: Unit = {
    val title = SettingsVersionTitle.format(
      versionName = "5.4.0",
      versionCode = 116,
      gitShortCommit = "8ab030e6",
      gitDirty = false,
      gitAvailable = true
    )

    assertEquals("v5.4.0-116 (8ab030e6)", title)
  }

  @Test
  def formatAddsDirtyMarkerWhenTrackedSourceChanged: Unit = {
    val title = SettingsVersionTitle.format(
      versionName = "5.4.0",
      versionCode = 116,
      gitShortCommit = "8ab030e6",
      gitDirty = true,
      gitAvailable = true
    )

    assertEquals("v5.4.0-116 (8ab030e6*)", title)
  }

  @Test
  def formatFallsBackToUnknownWhenGitMetadataUnavailable: Unit = {
    val title = SettingsVersionTitle.format(
      versionName = "5.4.0",
      versionCode = 116,
      gitShortCommit = "unknown",
      gitDirty = false,
      gitAvailable = false
    )

    assertEquals("v5.4.0-116 (unknown)", title)
  }

  @Test
  def settingsActivityUsesFormatterWithBuildConfigGitFields: Unit = {
    val source = read("app/src/main/java/finance/valet/SettingsActivity.scala")

    assertTrue(source.contains("GIT_AVAILABLE"))
    assertTrue(source.contains("GIT_DIRTY"))
    assertTrue(source.contains("GIT_SHORT_COMMIT"))
    assertTrue(source.contains("SettingsVersionTitle.format("))
  }

  private def findRepoRootFromCwdAncestry(start: Path): Option[Path] = {
    var current: Path = start

    while (current != null && !Files.isDirectory(current.resolve("app/src"))) {
      current = current.getParent
    }

    Option(current)
  }

  private lazy val repoRoot: Path =
    findRepoRootFromCwdAncestry(Paths.get("").toAbsolutePath.normalize).getOrElse {
      throw new IllegalStateException("Could not locate repo root containing app/src from current working directory ancestry")
    }

  private def read(path: String): String =
    Files.readString(repoRoot.resolve(path), StandardCharsets.UTF_8)
}
