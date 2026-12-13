package mckey_lib.ebc_sol

import mckey_lib.ebc_sol.input.{Config, Loader}
import utest.*

import java.nio.file.{Files, Path}

object LoaderTest extends TestSuite:

  private def remove(dir: Path): Unit =
    val listed = Files.list(dir)
    try listed.forEach(Files.delete(_))
    finally listed.close()
    Files.delete(dir)

  val tests = Tests:
    test("file name matches the site dump"):
      assert(Loader.fileName(2024, 1, 1) == "everybody_codes_e2024_q01_p1.txt")
      assert(Loader.fileName(2024, 1, 3) == "everybody_codes_e2024_q01_p3.txt")
      assert(Loader.fileName(2025, 15, 2) == "everybody_codes_e2025_q15_p2.txt")

    test("reads one part file and reports another part as missing"):
      val dir = Files.createTempDirectory("ebc-input")
      try
        val name = Loader.fileName(2024, 1, 2)
        Files.writeString(dir.resolve(name), "ABBAC\n")
        val loader = Loader(Config(dataDir = dir.toString))

        assert(loader.load(2024, 1, 2) == Right("ABBAC\n"))
        loader.load(2024, 1, 1) match
          case Left(EbcError.DataLoadError(message)) =>
            assert(message.contains("everybody_codes_e2024_q01_p1.txt"))
          case _ =>
            assert(false)
      finally remove(dir)
