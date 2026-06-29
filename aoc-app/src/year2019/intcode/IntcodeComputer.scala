package year2019.intcode

import scala.annotation.tailrec
import scala.collection.mutable

type Address = Long
type Value = Long
type Program = Vector[Value]

enum IntcodeState:
  case Running
  case Halted
  case InputSuspended

enum RunResult:
  case Output(value: Value)
  case Stopped(state: IntcodeState)

enum ParameterMode:
  case Position
  case Immediate
  case Relative

final class IntcodeException(message: String) extends RuntimeException(message)

object ParameterMode:
  def fromDigit(digit: Long): ParameterMode =
    digit match
      case 0 => ParameterMode.Position
      case 1 => ParameterMode.Immediate
      case 2 => ParameterMode.Relative
      case _ => throw IntcodeException(s"Unknown parameter mode $digit")

final class IntcodeComputer(program: Program):

  import IntcodeState.*
  import ParameterMode.*

  private val memory: mutable.Map[Address, Value] =
    mutable.Map
      .from(program.zipWithIndex.map { case (value, address) => address.toLong -> value })
      .withDefaultValue(0L)

  private val input: mutable.Queue[Value] =
    mutable.Queue.empty[Value]

  private val output: mutable.Queue[Value] =
    mutable.Queue.empty[Value]

  private var ip: Address = 0L
  private var relativeBase: Address = 0L
  private var innerState: IntcodeState = Running

  def state: IntcodeState =
    innerState

  def isHalted: Boolean =
    innerState == Halted

  def isWaitingForInput: Boolean =
    innerState == InputSuspended

  def instructionPointer: Address =
    ip

  def currentRelativeBase: Address =
    relativeBase

  def addInput(values: IterableOnce[Value]): Unit =
    input.enqueueAll(values)

  def addInput(value: Value): Unit =
    input.enqueue(value)

  def readOutput(): Option[Value] =
    if output.isEmpty then None
    else Some(output.dequeue())

  def drainOutput(): Vector[Value] =
    val result = output.toVector
    output.clear()
    result

  def memoryAt(address: Address): Value =
    read(address)

  def setMemory(address: Address, value: Value): Unit =
    checkAddress(address)
    memory(address) = value

  def debugMemory: Map[Address, Value] =
    memory.toMap

  def result: Value =
    memoryAt(0L)

  def run(inputs: IterableOnce[Value] = Nil): IntcodeState =
    addInput(inputs)

    if innerState == Halted then
      Halted
    else
      innerState = Running

      while innerState == Running do
        step()

      innerState

  def run(input: Value): IntcodeState =
    run(List(input))

  def runUntilOutput(inputs: IterableOnce[Value] = Nil): RunResult =
    addInput(inputs)

    if innerState == Halted then
      RunResult.Stopped(Halted)
    else
      innerState = Running

      while innerState == Running do
        step() match
          case Some(value) => return RunResult.Output(value)
          case None        => ()

      innerState match
        case Halted | InputSuspended => RunResult.Stopped(innerState)
        case Running        => throw IntcodeException("Unexpected running state after runUntilOutput")

  def runUntilOutput(input: Value): RunResult =
    runUntilOutput(List(input))

  private def step(): Option[Value] =
    val instruction = read(ip)

    (instruction % 100).toInt match
      case 1 =>
        binaryOp(instruction)(_ + _)
        None

      case 2 =>
        binaryOp(instruction)(_ * _)
        None

      case 3 =>
        if input.isEmpty then
          innerState = InputSuspended
        else
          val value = input.dequeue()
          writeParam(instruction, 1, value)
          ip += 2
        None

      case 4 =>
        val value = readParam(instruction, 1)
        output.enqueue(value)
        ip += 2
        Some(value)

      case 5 =>
        jumpIf(instruction)(_ != 0)
        None

      case 6 =>
        jumpIf(instruction)(_ == 0)
        None

      case 7 =>
        binaryOp(instruction) { (left, right) =>
          if left < right then 1L else 0L
        }
        None

      case 8 =>
        binaryOp(instruction) { (left, right) =>
          if left == right then 1L else 0L
        }
        None

      case 9 =>
        val value = readParam(instruction, 1)
        relativeBase += value
        ip += 2
        None

      case 99 =>
        innerState = Halted
        None

      case opcode =>
        throw IntcodeException(s"Unknown opcode $opcode at address $ip")

  private def binaryOp(instruction: Value)(f: (Value, Value) => Value): Unit =
    val left = readParam(instruction, 1)
    val right = readParam(instruction, 2)
    writeParam(instruction, 3, f(left, right))
    ip += 4

  private def jumpIf(instruction: Value)(predicate: Value => Boolean): Unit =
    val value = readParam(instruction, 1)
    val target = readParam(instruction, 2)

    if predicate(value) then
      if target < 0 then
        throw IntcodeException(s"Invalid negative jump target $target at address $ip")
      ip = target
    else
      ip += 3

  private def readParam(instruction: Value, offset: Int): Value =
    val mode = parameterMode(instruction, offset)
    val parameter = read(ip + offset)

    mode match
      case Position =>
        read(parameter)

      case Immediate =>
        parameter

      case Relative =>
        read(relativeBase + parameter)

  private def writeParam(instruction: Value, offset: Int, value: Value): Unit =
    val mode = parameterMode(instruction, offset)
    val parameter = read(ip + offset)

    val address =
      mode match
        case Position =>
          parameter

        case Relative =>
          relativeBase + parameter

        case Immediate =>
          throw IntcodeException(s"Immediate mode cannot write at address $ip")

    checkAddress(address)
    memory(address) = value

  private def parameterMode(instruction: Value, offset: Int): ParameterMode =
    val digit = instruction / pow10(offset + 1) % 10
    ParameterMode.fromDigit(digit)

  private def read(address: Address): Value =
    checkAddress(address)
    memory(address)

  private def checkAddress(address: Address): Unit =
    if address < 0 then
      throw IntcodeException(s"Invalid negative memory address $address")

  @tailrec
  private def pow10(exponent: Int, acc: Long = 1L): Long =
    if exponent <= 0 then acc
    else pow10(exponent - 1, acc * 10L)
