package day01

import scala.io.Source
import scala.util.Using

@main def main(): Unit =
  val input = Using.resource(Source.fromResource("day01/puzzle.in"))(_.mkString)

  val ids = parse(input)

  println(s"Part 1: ${part1(ids)}")
  println(s"Part 2: ${part2(ids)}")

def parse(input: String): Vector[Int] =
  input.linesIterator.map(_.toInt).toVector

def part1(ids: Vector[Int]): Int =
  val counter = ids.groupMapReduce(identity)(_ => 1)(_ + _)

  counter.toSeq
    .sortBy((_, v) => v)(using Ordering.Int.reverse)
    .take(3)
    .map((k, _) => k)
    .product

def part2(ids: Vector[Int]): Int =
  val counter = ids.groupMapReduce(identity)(_ => 1)(_ + _)

  counter.toSeq
    .sortBy((_, v) => v)
    .take(3)
    .map((k, _) => k)
    .product
