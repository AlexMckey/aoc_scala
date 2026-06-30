package year2019.day11

import year2019.intcode.{IntcodeComputer, IntcodeException, IntcodeState, Program}
import mckey_lib.geometry.grid.{Dir, Pos}
import mckey_lib.grid.MapGrid
import mckey_lib.grid.walker.Walker
import year2019.day11.Tile.Black
import year2019.intcode.IntcodeState.Running

import scala.collection.mutable

enum Tile:
  case Black, White

extension (tile: Tile)
  def toInput: Long = if tile == Tile.White then 1L else 0L
  def toChar: String  = if tile == Tile.White then "#" else " "

extension (code: Long)
  def toTile: Tile = code match
    case 0L => Tile.Black
    case 1L => Tile.White
    case _  => throw IntcodeException(s"Unknown tile code $code")

extension (walker: Walker)
  def turnBy(code: Long): Walker = code match
    case 0L => walker.turnLeft
    case 1L => walker.turnRight
    case _  => throw IntcodeException(s"Unknown turn code $code")

case class Robot(program: Program, start: Tile):
  private val brain    = IntcodeComputer(program)
  private var walker   = Walker.at(Pos.Zero, Dir.N)
  private val hull     = mutable.Map.empty[Pos, Tile].withDefaultValue(Tile.Black)
  private val painted  = mutable.Set.empty[Pos]

  hull(walker.pos) = start

  def run: this.type =
    while !brain.isHalted do
      val currentColor = hull(walker.pos)
      brain.run(currentColor.toInput) match
        case IntcodeState.Halted => // done
        case IntcodeState.InputSuspended =>
          brain.drainOutput() match
            case Vector(color, turn) =>
              hull(walker.pos) = color.toTile
              painted += walker.pos
              walker = walker.turnBy(turn).step
            case other =>
              throw IntcodeException(s"Expected 2 outputs, got ${other.size}: $other")
        case Running =>
          throw IntcodeException(s"Unknown robot state")
    this

  def countPainted: Int = painted.size

  def registrationIdentifier: String = MapGrid.fromMap(hull.toMap)
    .renderWithDefault(Black)(_.toChar)
