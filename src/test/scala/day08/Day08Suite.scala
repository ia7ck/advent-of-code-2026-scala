package day08

import scala.io.Source
import scala.util.Using

class Day08Suite extends munit.FunSuite:
  private def read(name: String): String =
    Using.resource(Source.fromResource(s"day08/$name"))(_.mkString)

  test("Part 1"):
    val input = read("example.in")
    val (seed, password) = parse(input)
    val expected = read("example.part1.out").stripTrailing
    assertEquals(part1(seed, password), expected)

  test("Part 2"):
    val input = read("example.in")
    val (seed, password) = parse(input)
    val expected = read("example.part2.out").stripTrailing
    assertEquals(part2(seed, password), expected)
