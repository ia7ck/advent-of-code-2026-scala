package day01

import scala.io.Source
import scala.util.Using

class Day01Suite extends munit.FunSuite:
  private def read(name: String): String =
    Using.resource(Source.fromResource(s"day01/$name"))(_.mkString)

  Seq(
    (1, part1),
    (2, part2)
  ).foreach { (part, solve) =>
    test(s"Part $part"):
      val input = read("example.in")
      val expected = read(s"example.part$part.out").stripTrailing.toInt
      assertEquals(solve(parse(input)), expected)
  }
