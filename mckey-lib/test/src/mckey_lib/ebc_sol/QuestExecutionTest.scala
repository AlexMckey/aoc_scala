package mckey_lib.ebc_sol

import mckey_lib.ebc_sol.execution.{PartInputs, PartStatus, QuestExecution, QuestRunner}
import mckey_lib.ebc_sol.input.{Config, Loader}
import mckey_lib.parser.{Line, Parse}
import mckey_lib.parser.Parse.given
import utest.*

import java.nio.file.{Files, Path}

object QuestExecutionTest extends TestSuite:

  private def remove(dir: Path): Unit =
    val listed = Files.list(dir)
    try listed.forEach(Files.delete(_))
    finally listed.close()
    Files.delete(dir)

  val tests = Tests:
    test("parts keep independent parsers, and a parse error skips that solve only"):
      var part1Calls = 0
      val quest = new Quest:
        val id = QuestId(2024, 2, "Sample")
        val part1 = new Part[Int]:
          override def solve(n: Int): EResult =
            part1Calls += 1
            Right(n)
        val part2 = new Part[List[Line]]:
          override val expected = Some(2)
          override val tests = List(PartTest("lines", "a\nb", Some(2)))
          override def solve(lines: List[Line]): EResult =
            Right(lines.length)
        val part3 = new Part[Int]:
          override def solve(n: Int): EResult =
            Left(EbcError.Unsolved("later"))

      val result = quest.run(PartInputs("nope", "a\nb", "4"))
      val partTests = quest.test()

      assert(part1Calls == 0)
      assert(result.parts(0).status == PartStatus.Error)
      assert(result.parts(0).solving.executionTime == 0L)
      assert(result.parts(1).result == Right(2))
      assert(result.parts(1).status == PartStatus.Passed)
      assert(result.parts(2).status == PartStatus.Unsolved)
      assert(partTests.length == 1)
      assert(partTests.head.testName == "lines")
      assert(partTests.head.run.part == 2)
      assert(partTests.head.run.result == Right(2))

    test("each part can override parse"):
      val quest = new Quest:
        val id = QuestId(2024, 5)
        val part1 = new Part[Int]:
          override def parse(input: String) =
            summon[Parse[Int]].sepBy(";").map(_.sum).parse(input)
          override def solve(n: Int): EResult = Right(n)
        val part2 = new Part[Int]:
          override def solve(n: Int): EResult = Right(n + 1)
        val part3 = new Part[String]:
          override def parse(input: String) = Right(input.trim)
          override def solve(text: String): EResult = Right(text.length)

      val result = quest.run(PartInputs("1;2;3", "10", " ab "))

      assert(result.parts(0).result == Right(6))
      assert(result.parts(1).result == Right(11))
      assert(result.parts(2).result == Right(2))

    test("a wrong expected answer is failed"):
      val quest = new Quest:
        val id = QuestId(2024, 4)
        val part1 = new Part[Int]:
          override val expected = Some(1)
          override def solve(n: Int): EResult = Right(n)
        val part2 = new Part[Int]:
          override def solve(n: Int): EResult = Right(0)
        val part3 = new Part[Int]:
          override def solve(n: Int): EResult = Right(0)

      val result = quest.run(PartInputs("7", "1", "1"))

      assert(result.parts.head.status == PartStatus.Failed)

    test("toEResult converts ParseError to EbcError.ParseError"):
      val parsed = Left(mckey_lib.parser.ParseError("bad input").inField("line[0]"))
      assert(parsed.toEResult == Left(EbcError.ParseError("parse error (line[0]): bad input")))

    test("missing parser reuses the shared AutoParse hint"):
      val part = new Part[List[String]] {}
      val message = part.parse("a").swap.toOption.get.message
      assert(message.contains("List[Line]"))

    test("a missing file and a thrown solve stay on their own parts"):
      val dir = Files.createTempDirectory("ebc-run")
      try
        Files.writeString(dir.resolve(Loader.fileName(2024, 8, 1)), "5")
        Files.writeString(dir.resolve(Loader.fileName(2024, 8, 3)), "4")
        var seenPart3 = 0
        val quest = new Quest:
          val id = QuestId(2024, 8, "Partial")
          val part1 = new Part[Int]:
            override val expected = Some(6)
            override def solve(n: Int): EResult = throw new IllegalStateException("boom")
          val part2 = new Part[Int]:
            override def solve(n: Int): EResult = Right(n)
          val part3 = new Part[Int]:
            override val expected = Some(8)
            override def solve(n: Int): EResult =
              seenPart3 += 1
              Right(n * 2)

        val result = QuestRunner.runQuest(quest, Config(dataDir = dir.toString, debug = false))

        assert(result.parts(0).ran == false)
        assert(result.parts(0).result match
          case Left(EbcError.RuntimeError(message)) => message.contains("boom")
          case _                                    => false
        )
        assert(result.parts(1).ran == false)
        assert(result.parts(1).result match
          case Left(EbcError.DataLoadError(message)) =>
            message.contains("everybody_codes_e2024_q08_p2.txt")
          case _ => false
        )
        assert(result.parts(2).result == Right(8))
        assert(result.parts(2).status == PartStatus.Passed)
        assert(seenPart3 == 1)
      finally remove(dir)

    test("runPart reads only the requested part file and its own samples"):
      val dir = Files.createTempDirectory("ebc-one-part")
      try
        Files.writeString(dir.resolve(Loader.fileName(2024, 9, 2)), "4")
        var seenPart1 = 0
        var seenPart2 = 0
        var seenPart3 = 0
        val quest = new Quest:
          val id = QuestId(2024, 9, "One part")
          val part1 = new Part[Int]:
            override val tests = List(PartTest("other", "1", Some(1)))
            override def solve(n: Int): EResult =
              seenPart1 += 1
              Right(n)
          val part2 = new Part[Int]:
            override val tests = List(PartTest("double", "3", Some(6)))
            override val expected = Some(8)
            override def solve(n: Int): EResult =
              seenPart2 += 1
              Right(n * 2)
          val part3 = new Part[Int]:
            override def solve(n: Int): EResult =
              seenPart3 += 1
              Right(n)

        val config = Config(dataDir = dir.toString, debug = false)
        val result = QuestRunner.runOne(quest, 2, config)

        assert(result.part == 2)
        assert(result.result == Right(8))
        assert(result.status == PartStatus.Passed)
        assert(seenPart2 == 1)

        val tests = QuestExecution.testPart(quest, 2)

        assert(seenPart1 == 0)
        assert(seenPart2 == 2)
        assert(seenPart3 == 0)
        assert(tests.length == 1)
        assert(tests.head.testName == "double")
        assert(tests.head.run.result == Right(6))
      finally remove(dir)

    test("an omitted part is skipped and its file is not read"):
      val dir = Files.createTempDirectory("ebc-partial-quest")
      try
        Files.writeString(dir.resolve(Loader.fileName(2024, 10, 1)), "5")
        val quest = new Quest:
          val id = QuestId(2024, 10, "Partial quest")
          val part1 = new Part[Int]:
            override val tests = List(PartTest("sample", "2", Some(2)))
            override val expected = Some(5)
            override def solve(n: Int): EResult = Right(n)

        val config = Config(dataDir = dir.toString, debug = false)
        val result = QuestRunner.runQuest(quest, config)
        val defined = quest.run(PartInputs("4", "unused", "unused"))

        assert(quest.parts.map(_._1) == List(1))
        assert(result.parts.map(_.part) == List(1))
        assert(result.parts.head.result == Right(5))
        assert(result.parts.head.status == PartStatus.Passed)
        assert(quest.test().map(_.testName) == List("sample"))
        assert(defined.parts.map(_.part) == List(1))
        assert(defined.parts.head.result == Right(4))
        val missing = assertThrows[IllegalArgumentException]:
          QuestRunner.runOne(quest, 2, config)
        assert(missing.getMessage.contains("not defined"))
      finally remove(dir)

    test("part3 can stay undeclared while part2 is present"):
      val quest = new Quest:
        val id = QuestId(2024, 11, "Two parts")
        val part1 = new Part[Int]:
          override def solve(n: Int): EResult = Right(n)
        val part2 = new Part[Int]:
          override def solve(n: Int): EResult = Right(n + 1)
      val result = quest.run(PartInputs("4", "7", "unused"))
      assert(result.parts.map(_.part) == List(1, 2))
      assert(result.parts(1).result == Right(8))
