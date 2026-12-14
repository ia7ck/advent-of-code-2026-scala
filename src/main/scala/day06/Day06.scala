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
type Coordinates = Map[Int, (Int, Int)]

def parse(input: String): Connections =
  val edges = input.linesIterator.flatMap { case s"$id-$neighbors" =>
    for x <- neighbors.split(",").map(_.toInt)
    yield (id.toInt, x)
  }

  edges.flatMap(e => Iterator(e, e.swap)).toSet.groupMap(_._1)(_._2)

def parsePart2(input: String): (Coordinates, Int) =
  val lines = input.linesIterator.toVector
  assert(lines.length == 4)
  val coordinates = lines
    .take(3)
    .zipWithIndex
    .map {
      case (s"$x,$y", i) => (i + 1) -> (x.toInt, y.toInt)
      case _             => ???
    }
    .toMap
  (coordinates, lines.last.toInt)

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
    for v <- connections(u) do
      deg(v) -= 1
      if deg(v) == 2 then queue.enqueue(v)

  last

def part2(
    connections: Connections,
    knownCoordinates: Coordinates,
    target: Int
): (Int, Int) =
  val deg = connections.map((u, vs) => (u, vs.size)).toMap

  var row = {
    val start = deg.find((_, d) => d == 2).map((v, _) => v).get
    val next = connections(start).head
    Vector(start, next)
  }
  while row.length * row.length < connections.size do
    for v <- connections(row.last) do
      if deg(v) <= 3 && !row.contains(v) then row = row :+ v

  val coordinates = mutable.Map.empty[Int, (Int, Int)]
  for (v, j) <- row.zipWithIndex do coordinates(v) = (0, j)

  var rows = Vector(row)
  while coordinates.size < connections.size do
    var nextRow = Vector.empty[Int]
    for u <- rows.last do
      val (i, j) = coordinates(u)
      for v <- connections(u) do
        if !coordinates.contains(v) then
          coordinates(v) = (i + 1, j)
          nextRow = nextRow :+ v
    rows = rows :+ nextRow

  val n = rows.length
  val correct = orientations(n, coordinates.toMap)
    .find(c =>
      knownCoordinates.toVector.combinations(2).forall {
        case Vector((v1, (i1, j1)), (v2, (i2, j2))) =>
          val (i3, j3) = c(v1)
          val (i4, j4) = c(v2)
          i1 - i2 == i3 - i4 && j1 - j2 == j3 - j4
        case _ => ???
      }
    )
    .get
  val (di, dj) = {
    val (i1, j1) = knownCoordinates(1)
    val (i2, j2) = correct(1)
    (i1 - i2, j1 - j2)
  }
  val (i, j) = correct(target)

  (i + di, j + dj)

def orientations(n: Int, coords: Coordinates): Vector[Coordinates] =
  def rotate(c: Coordinates): Coordinates =
    c.view.mapValues((i, j) => (n - j - 1, i)).toMap

  def flip(c: Coordinates): Coordinates =
    c.view.mapValues((i, j) => (i, n - j - 1)).toMap

  val rotations = Vector.iterate(coords, 4)(rotate)
  rotations ++ rotations.map(flip)
