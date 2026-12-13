package day06

import scala.io.Source
import scala.util.Using

import scala.collection.mutable

@main def main() =
  def read(name: String): String =
    Using.resource(Source.fromResource(s"day06/$name"))(_.mkString)

  val connections = parse(read("puzzle.in"))
  val (positions, target) = parsePart2(read("puzzle.part2.in"))
  val (x, y) = part2(connections, positions, target)

  println(s"Part 1: ${part1(connections)}")
  println(s"Part 2: $x,$y")

type Connections = Map[Int, Set[Int]]
type Positions = Map[Int, (Int, Int)]

def parse(input: String): Connections =
  val edges = input.linesIterator.flatMap { case s"$id-$neighbors" =>
    for x <- neighbors.split(",").map(_.toInt)
    yield (id.toInt, x)
  }

  edges.flatMap(e => Iterator(e, e.swap)).toSet.groupMap(_._1)(_._2)

def parsePart2(input: String): (Positions, Int) =
  val lines = input.linesIterator.toVector
  assert(lines.length == 4)
  val positions = lines
    .take(3)
    .zipWithIndex
    .map {
      case (s"$x,$y", i) => (i + 1) -> (x.toInt, y.toInt)
      case _             => ???
    }
    .toMap
  (positions, lines.last.toInt)

def part1(connections: Connections): Int =
  val deg = mutable.Map.empty[Int, Int].withDefaultValue(0)
  for
    (u, vs) <- connections
    v <- vs
  do deg(v) += 1

  var last = 0
  val queue = mutable.Queue.empty[Int]
  for (v, d) <- deg do if d == 2 then queue.enqueue(v)
  while queue.nonEmpty do
    val u = queue.dequeue()
    last = u
    deg(u) -= 1
    for v <- connections(u) do
      deg(v) -= 1
      if deg(v) == 2 then queue.enqueue(v)

  last

def part2(
    connections: Connections,
    positions: Positions,
    target: Int
): (Int, Int) = ???
