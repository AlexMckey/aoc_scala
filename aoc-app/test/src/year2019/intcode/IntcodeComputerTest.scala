package year2019.intcode

import scala.reflect.ClassTag

import utest.*

object IntcodeComputerTest extends TestSuite:

  private def caught[A <: Throwable](body: => Unit)(using ClassTag[A]): A =
    try
      body
      throw new java.lang.AssertionError("Expected exception was not thrown")
    catch
      case error: A => error

  val tests = Tests {
    test("run executes arithmetic and exposes memory zero as result") {
      val computer = IntcodeComputer(Vector(1, 0, 0, 0, 99))

      val state = computer.run()

      assert(state == IntcodeState.Halted)
      assert(computer.result == 2L)
      assert(computer.memoryAt(0L) == 2L)
    }

    test("run suspends when input is missing and resumes with queued input") {
      val computer = IntcodeComputer(Vector(3, 0, 4, 0, 99))

      assert(computer.run() == IntcodeState.InputSuspended)
      assert(computer.isWaitingForInput)

      assert(computer.run(List(42L)) == IntcodeState.Halted)
      assert(computer.drainOutput() == Vector(42L))
      assert(computer.drainOutput().isEmpty)
    }

    test("runUntilOutput returns one output and later reports the stopped state") {
      val computer = IntcodeComputer(Vector(3, 0, 4, 0, 99))

      assert(computer.runUntilOutput() == RunResult.Stopped(IntcodeState.InputSuspended))
      assert(computer.runUntilOutput(List(7L)) == RunResult.Output(7L))
      assert(computer.readOutput() == Some(7L))
      assert(computer.runUntilOutput() == RunResult.Stopped(IntcodeState.Halted))
      assert(computer.runUntilOutput() == RunResult.Stopped(IntcodeState.Halted))
    }

    test("relative mode supports quine programs") {
      val program = Vector[Value](109, 1, 204, -1, 1001, 100, 1, 100, 1008, 100, 16, 101, 1006, 101, 0, 99)
      val computer = IntcodeComputer(program)

      assert(computer.run() == IntcodeState.Halted)
      assert(computer.drainOutput() == program)
    }

    test("sparse memory defaults to zero and can be written beyond the program") {
      val computer = IntcodeComputer(Vector(1101, 40, 2, 1000, 4, 1000, 99))

      assert(computer.memoryAt(999L) == 0L)
      assert(computer.run() == IntcodeState.Halted)
      assert(computer.memoryAt(1000L) == 42L)
      assert(computer.drainOutput() == Vector(42L))
    }

    test("negative addresses fail fast") {
      val computer = IntcodeComputer(Vector(109, -10, 204, 0, 99))

      val error = caught[IntcodeException] {
        computer.run()
      }

      assert(error.getMessage == "Invalid negative memory address -10")
    }

    test("immediate mode cannot be used for write parameters") {
      val computer = IntcodeComputer(Vector(103, 0, 99))

      val error = caught[IntcodeException] {
        computer.run(List(1L))
      }

      assert(error.getMessage == "Immediate mode cannot write at address 0")
    }
  }
end IntcodeComputerTest
