package day07

import scala.io.Source
import scala.util.Using

class Day07Suite extends munit.FunSuite:
  private def read(name: String): String =
    Using.resource(Source.fromResource(s"day07/$name"))(_.mkString)

  test("Part 1"):
    val input = read("example.in")
    val (x, y) = part2(parse(input))
    val expected = read("example.part1.out").stripTrailing
    assertEquals(s"$x,$y", expected)
