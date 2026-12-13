package day05

import scala.io.Source
import scala.util.Using

class Day05Suite extends munit.FunSuite:
  private def read(name: String): String =
    Using.resource(Source.fromResource(s"day05/$name"))(_.mkString)

  test("Part 1"):
    val input = read("example.in")
    val expected = read("example.part1.out").stripTrailing.toInt
    assertEquals(part1(parse(input)), expected)

  test("Part 2"):
    val input = read("example.in")
    val expected = read("example.part2.out").stripTrailing.toInt
    assertEquals(part2(parse(input)), expected)
