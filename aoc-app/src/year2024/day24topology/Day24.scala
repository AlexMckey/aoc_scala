package year2024.day24topology

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import year2024.Year2024Day
import year2024.day24.{Circuit, Day24, Gate, GateType}
import year2024.day24.given

type Input = Circuit

object Day24Topology extends Year2024Day[Input](24, "Crossed Wires", "topology"):
  private def suspiciousOutputs(circuit: Circuit): String =
    val consumers = circuit.gates.valuesIterator
      .flatMap(gate => Iterator(gate.left -> gate, gate.right -> gate))
      .toList
      .groupMap(_._1)(_._2)
    val lastOutput = circuit.gates.keysIterator.filter(_.startsWith("z")).max

    circuit.gates.iterator.collect:
      case (output, Gate(kind, left, right))
          if output.startsWith("z") && output != lastOutput && kind != GateType.XOR => output
      case (output, Gate(GateType.XOR, left, right))
          if !Set(left.head, right.head, output.head).exists("xyz".contains) => output
      case (output, Gate(GateType.AND, left, right))
          if Set(left, right) != Set("x00", "y00") && !consumers.getOrElse(output, Nil).exists(_.kind == GateType.OR) => output
      case (output, Gate(GateType.XOR, left, right))
          if Set(left.head, right.head) == Set('x', 'y') && Set(left, right) != Set("x00", "y00") &&
            !consumers.getOrElse(output, Nil).exists(_.kind == GateType.XOR) => output
    .toList
    .sorted
    .mkString(",")

  override def part1(circuit: Input): EResult = circuit.output("z").toRight

  override def part2(circuit: Input): EResult = suspiciousOutputs(circuit).toRight

  override val tests: List[TestCase] = Day24.tests

  override val expected: ExpectedResult = Day24.expected

@main def run(): Unit = Day24Topology.runStandalone

// Year 2024 Day 24 topology: Crossed Wires
//   === TEST: Official small sample ===
// [V] Part 1: 4
//   === TEST: Official large sample ===
// [V] Part 1: 2024
//
// === Running on Real Data ===
// Parse : [ 7.59ms | 376.90KB ]
// [V] Part 1: [ 18.9ms | 3.33MB ] -> 38869984335432
// [V] Part 2: [ 10.8ms | 288.84KB ] -> drg,gvw,jbp,jgc,qjb,z15,z22,z35
