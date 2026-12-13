package e2024.q01

import e2024.Year2024Quest
import mckey_lib.ebc.*
import mckey_lib.syntax.*

/** The whole file is the part input. There is no global `Parse[String]`. */
given Parse[String] = Parse.total(_.stripLineEnd)

object Quest01 extends Year2024Quest(1, "The Battle for the Farmlands"):

  private def potions(ch: Char): Int = ch match
    case 'B' => 1
    case 'C' => 3
    case 'D' => 5
    case _   => 0

  /** Each pair of real creatures in the group adds one extra potion. */
  private def potionsNeed(group: String): Int =
    val creatures = group.count(_ != 'x')
    group.iterator.map(potions).sum + creatures * (creatures - 1)

  val part1 = new Part[String]:
    override val tests = List(PartTest("Sample", "ABBAC", Some(5)))
    override val expected = Some(0)

    override def solve(creatures: String): EResult =
      creatures.iterator.map(potions).sum.toRight

  val part2 = new Part[String]:
    override val tests = List(PartTest("Sample", "AxBCDDCAxD", Some(28)))
    override val expected = Some(8)

    override def solve(creatures: String): EResult =
      creatures.sliding(2, 2).map(potionsNeed).sum.toRight

  val part3 = new Part[String]:
    override val tests = List(PartTest("Sample", "xBxAAABCDxCC", Some(30)))
    override val expected = Some(18)

    override def solve(creatures: String): EResult =
      creatures.sliding(3, 3).map(potionsNeed).sum.toRight

@main def run(): Unit = Quest01.runAllParts