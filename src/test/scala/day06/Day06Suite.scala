package day06

import scala.io.Source
import scala.util.Using

class Day06Suite extends munit.FunSuite:
  private def read(name: String): String =
    Using.resource(Source.fromResource(s"day06/$name"))(_.mkString)

  test("Part 1"):
    val input = read("example.in")
    val expected = read("example.part1.out").stripTrailing.toInt
    assertEquals(part1(parse(input)), expected)

  test("Part 2"):
    val connections = parse(read("example.in"))
    val (coordinates, target) = parsePart2(read("example.part2.in"))
    val (x, y) = part2(connections, coordinates, target)
    assertEquals(s"$x,$y", read("example.part2.out").stripTrailing)
