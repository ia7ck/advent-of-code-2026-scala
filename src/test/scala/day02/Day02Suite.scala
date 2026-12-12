package day02

import scala.io.Source
import scala.util.Using

class Day02Suite extends munit.FunSuite:
  private def read(name: String): String =
    Using.resource(Source.fromResource(s"day02/$name"))(_.mkString)

  Seq(1, 2, 3, 4).foreach { i =>
    test(s"Part 1.$i"):
      val program = read(s"example.part1.$i.in").stripTrailing
      val expected = read(s"example.part1.$i.out").stripTrailing.toInt
      assertEquals(part1(program), expected)
  }

  Seq(1, 2, 3, 4).foreach { i =>
    test(s"Part 2.$i"):
      val program = read(s"example.part2.$i.in").stripTrailing
      val expected = read(s"example.part2.$i.out").stripTrailing.toInt
      assertEquals(part2(program), expected)
  }
