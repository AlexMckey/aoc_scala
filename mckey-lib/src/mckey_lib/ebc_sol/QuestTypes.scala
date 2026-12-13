package mckey_lib.ebc_sol

type Year = Int
type QuestNo = Int

type Result = Int | Long | String

case class QuestId(year: Year, quest: QuestNo, title: String = "", altId: String = "")

enum EbcError:
  case Unsolved(message: String = "Not implemented yet")
  case ParseError(message: String)
  case RuntimeError(message: String)
  case DataLoadError(message: String)

type EResult = Either[EbcError, Result]

given CanEqual[Result, Result] = CanEqual.derived

/** Sample for one part. Parts do not share a sample input. */
case class PartTest(name: String, input: String, expected: Option[Result] = None)
