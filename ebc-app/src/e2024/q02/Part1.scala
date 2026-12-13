package e2024.q02

import mckey_lib.ebc.*
import mckey_lib.syntax.*

object Part1 extends Part[Inscription]:
  override val tests = List(
    PartTest("Overlap", "WORDS:QAQ\n\nQAQAQ", Some(2)),
    PartTest("Sample", "WORDS:THE,OWE,MES,ROD,HER\n\nTHERE IS THE END", Some(3))
  )
  override val expected = Some(36)

  override def solve(inscription: Inscription): EResult =
    inscription.words.map(countOccurrences(inscription.text, _)).sum.toRight

@main def run1(): Unit = Quest02.runPart(1)
