package mckey_lib.aoc_sol.input

import java.nio.file.Paths

given defaultConfig: Config = Config()

case class Config():
  private val AocSessionEnv = "AOC_SESSION"
  private val AocDataDirEnv = "AOC_DATA_DIR"
  private val AocDebugEnv = "AOC_DEBUG"

  private val osDefaultPath: Option[String] =
    System.getProperty("os.name").toLowerCase.takeWhile(_ != ' ') match
      case "linux" =>
        Some(Paths.get(System.getProperty("user.home"), "Devs", "AoC", "AoCInput").toString)
      case "windows" =>
        Some("""d:/YandexDisk/Devs/AoC/AoCInput/""")
      case _ =>
        None

  // Default directory containing puzzle inputs.
  val dataDir: String =
    sys.env
      .get(AocDataDirEnv)
      .map(_.trim)
      .filter(_.nonEmpty)
      .orElse(osDefaultPath)
      .getOrElse:
        throw IllegalStateException(
          s"Cannot determine AoC input directory. Set the $AocDataDirEnv environment variable."
        )

  // Download missing inputs from the Advent of Code site.
  val loadFromSite: Boolean = true

  // Re-throw solution exceptions with full stack traces.
  val debug: Boolean =
    sys.env.get(AocDebugEnv).exists(_.trim.equalsIgnoreCase("true"))

  // Session token used to access the Advent of Code site.
  val aocToken: Option[String] =
    sys.env.get(AocSessionEnv).map(_.trim).filter(_.nonEmpty)
