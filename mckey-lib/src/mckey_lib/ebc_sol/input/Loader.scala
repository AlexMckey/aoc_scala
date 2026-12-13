package mckey_lib.ebc_sol.input

import mckey_lib.ebc_sol.{EbcError, QuestNo, Year}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import scala.util.Try

/** Loads one part from `{dataDir}/everybody_codes_e{year}_q{quest}_p{part}.txt`. */
class Loader(config: Config):
  private val FileCharset = StandardCharsets.UTF_8

  def load(year: Year, quest: QuestNo, part: Int): Either[EbcError, String] =
    val inputPath = dataPath(year, quest, part)
    if Files.exists(inputPath) then readFile(inputPath)
    else Left(EbcError.DataLoadError(s"Input file not found: $inputPath"))

  private def dataPath(year: Year, quest: QuestNo, part: Int): Path =
    Paths.get(config.dataDir, Loader.fileName(year, quest, part))

  private def readFile(path: Path): Either[EbcError, String] =
    Try(Files.readString(path, FileCharset))
      .toEither
      .left
      .map(ex => EbcError.DataLoadError(s"Failed to read file: ${ex.getMessage}"))

object Loader:
  /** Site dump name, for example `everybody_codes_e2024_q01_p1.txt`. */
  def fileName(year: Year, quest: QuestNo, part: Int): String =
    f"everybody_codes_e${year}_q${quest}%02d_p$part.txt"
