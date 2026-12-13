package mckey_lib.ebc_sol

/** One Everybody Codes quest.
  *
  * Declare each part when its statement exists. `part2` and `part3` stay out
  * of the run until then. Each declared part loads its own file and parses it
  * into its own `Input`. Shared helpers live on the quest object, or in another
  * file of the same package. Wire a part that grew into its own file with
  * `val part1 = Part1`.
  */
abstract class Quest extends RunnableQuest
