package day09

import scala.io.Source
import scala.util.Using

class Day09Suite extends munit.FunSuite:
  private def read(name: String): String =
    Using.resource(Source.fromResource(s"day09/$name"))(_.mkString)

  (1 to 3).foreach { i =>
    test(s"Part 1.$i"):
      val input = read(s"example.part1.$i.in")
      val expected = read(s"example.part1.$i.out").stripTrailing.toLong
      assertEquals(part1(parse(input)), expected)
  }

  (1 to 3).foreach { i =>
    test(s"Part 2.$i"):
      val input = read(s"example.part1.$i.in")
      val expected = read(s"example.part2.$i.out").stripTrailing.toLong
      assertEquals(part2(parse(input)), expected)
  }
