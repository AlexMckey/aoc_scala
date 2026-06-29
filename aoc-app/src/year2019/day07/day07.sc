import mckey_lib.parser.Parser
import year2019.intcode.{IntcodeComputer, IntcodeState, Program, RunResult}

given Parser[Program] = Parser.longs.map(_.toVector)

val linearSample1 = "3,15,3,16,1002,16,10,16,1,16,15,15,4,15,99,0,0"
val linearSample2 = "3,23,3,24,1002,24,10,24,1002,23,-1,23,101,5,23,23,1,24,23,23,4,23,99,0,0"
val linearSample3 = "3,31,3,32,1002,32,10,32,1001,31,-2,31,1007,31,0,33,1002,33,7,33,1,33,31,31,1,32,31,31,4,31,99,0,0,0"

val feedbackSample1 = "3,26,1001,26,-4,26,3,27,1002,27,2,27,1,27,26,27,4,27,1001,28,-1,28,1005,28,6,99,0,0,5"
val feedbackSample2 = "3,52,1001,52,-5,52,3,53,1,52,56,54,1007,54,5,55,1005,55,26,1001,54,-5,54,1105,1,12,1,53,54,53,1008,54,0,55,1001,55,1,55,2,53,55,53,4,53,1001,56,-1,56,1005,56,6,99,0,0,0,0,10"

def parse(raw: String): Program =
  summon[Parser[Program]].parse(raw).toOption.get

def runOnce(signal: Long, amplifiers: IndexedSeq[IntcodeComputer]): Long =
  amplifiers.foldLeft(signal): (nextSignal, amplifier) =>
    amplifier.runUntilOutput(List(nextSignal)) match
      case RunResult.Output(value) => value
      case RunResult.Stopped(_)    => nextSignal

def runWithFeedback(signal: Long, amplifiers: IndexedSeq[IntcodeComputer]): Long =
  var currentSignal = signal

  while amplifiers.last.state != IntcodeState.Halted do
    amplifiers.foreach: amplifier =>
      amplifier.runUntilOutput(List(currentSignal)) match
        case RunResult.Output(value) =>
          currentSignal = value
        case RunResult.Stopped(_) =>

  currentSignal

def init(program: Program, phases: IndexedSeq[Int]): IndexedSeq[IntcodeComputer] =
  val amplifiers = phases.map: phase =>
    val computer = IntcodeComputer(program)
    computer.addInput(List(phase.toLong))
    computer

  amplifiers

def maxSignal(
    program: Program,
    phases: Range,
    runAmplifiers: (Long, IndexedSeq[IntcodeComputer]) => Long
): Long =
  phases.permutations
    .map: phaseSettings =>
      runAmplifiers(0L, init(program, phaseSettings))
    .max

assert(maxSignal(parse(linearSample1), 0 to 4, runOnce) == 43210L)
assert(maxSignal(parse(linearSample2), 0 to 4, runOnce) == 54321L)
assert(maxSignal(parse(linearSample3), 0 to 4, runOnce) == 65210L)

assert(maxSignal(parse(feedbackSample1), 5 to 9, runWithFeedback) == 139629729L)
assert(maxSignal(parse(feedbackSample2), 5 to 9, runWithFeedback) == 18216L)
