package day04

import scala.io.Source
import scala.util.Using

class Day04Suite extends munit.FunSuite:
  private def read(name: String): String =
    Using.resource(Source.fromResource(s"day04/$name"))(_.mkString)

  (1 to 6).foreach { i =>
    test(s"Part 1.$i"):
      val input = read(s"example.part1.$i.in")
      val expected = read(s"example.part1.$i.out").stripTrailing.toInt
      assertEquals(part1(parse(input)), expected)
  }

  test("Part 2"):
    val input = read("example.part2.in")
    val expected = read("example.part2.out").stripTrailing.toInt
    assertEquals(part2(parse(input)), expected)
