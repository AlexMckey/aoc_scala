package e2024

import e2024.q01.Quest01
import e2024.q02.Quest02
import mckey_lib.ebc.*
import mckey_lib.ebc.given

val YEAR = 2024

abstract class Year2024Quest(quest: Int, title: String = "", alt: String = "") extends Quest:
  val id = QuestId(YEAR, quest, title, alt)

object Year2024 extends YearRunner(YEAR, summon[Config]):
  override def quests: List[Quest] =
    List(
      Quest01,
      Quest02,
    )

@main def main(): Unit = Year2024.runAll()
