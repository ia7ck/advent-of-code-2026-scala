package day02

import scala.io.Source
import scala.util.Using

@main def main(): Unit =
  val program =
    Using.resource(Source.fromResource("day02/puzzle.in"))(
      _.mkString.stripTrailing
    )

  println(s"Part 1: ${part1(program)}")
  println(s"Part 2: ${part2(program)}")

def part1(program: String): Int =
  var waypoints = Iterator.continually("roygbv").flatten
  waypoints.next() // 'r'

  var total_distance = 0
  for ch <- program do
    val i = waypoints.indexOf(ch)
    assert(i != -1)
    total_distance += i + 1

  total_distance

def part2(program: String): Int =
  part1(rearrange(program))

def rearrange(program: String): String =
  program.sortBy(ch => "oygbvr".indexOf(ch))(using Ordering.Int.reverse)
