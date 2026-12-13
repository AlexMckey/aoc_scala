package mckey_lib.ebc_sol.input

import java.nio.file.Paths

case class Config(
  dataDir: String = Config.defaultDataDir,
  debug: Boolean = Config.defaultDebug
)

object Config:
  val DataDirEnv = "EBC_DATA_DIR"
  val DebugEnv = "EBC_DEBUG"
  val WindowsDataDir = """d:/YandexDisk/Devs/EBC/Input/"""

  def defaultDataDir: String =
    sys.env
      .get(DataDirEnv)
      .map(_.trim)
      .filter(_.nonEmpty)
      .orElse(osDefaultPath)
      .getOrElse:
        throw IllegalStateException(
          s"Cannot determine Everybody Codes input directory. Set the $DataDirEnv environment variable."
        )

  def defaultDebug: Boolean =
    sys.env.get(DebugEnv).exists(_.trim.equalsIgnoreCase("true"))

  private def osDefaultPath: Option[String] =
    System.getProperty("os.name").toLowerCase.takeWhile(_ != ' ') match
      case "linux" =>
        Some(Paths.get(System.getProperty("user.home"), "Devs", "EBC", "Input").toString)
      case "windows" =>
        Some(WindowsDataDir)
      case _ =>
        None

given defaultConfig: Config = Config()
