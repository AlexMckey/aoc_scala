package e2024.q02

import mckey_lib.ebc.*
import mckey_lib.syntax.*

object Part2 extends Part[Inscription]:
  override val tests = List(
    PartTest("One line", "WORDS:THE,OWE\n\nCAT THE DOG", Some(3))
  )
  override val expected = Some(5248)

  override def solve(inscription: Inscription): EResult =
    coveredCount(inscription.text, Inscription.withReverses(inscription.words)).toRight

@main def run2(): Unit = Quest02.runPart(2)
