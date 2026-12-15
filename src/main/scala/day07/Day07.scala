package day07

import scala.io.Source
import scala.util.Using

import scala.collection.mutable

@main def main() =
  val input = Using.resource(Source.fromResource("day07/puzzle.in"))(_.mkString)

  val locationInstructions = parse(input)

  println(s"Part 1: ${part1(locationInstructions)}")
  println(s"Part 2: ${part2(locationInstructions)}")

enum LocationInstruction:
  def name: String;

  case Absolute(name: String, x: Int, y: Int)
  case Relative(name: String, dx: Int, dy: Int, from: String)
  case Midpoint(name: String, a: String, b: String)

  def names(): Vector[String] = this match
    case Absolute(name, _, _)       => Vector(name)
    case Relative(name, _, _, from) => Vector(name, from)
    case Midpoint(name, a, b)       => Vector(name, a, b)

def parse(input: String): Vector[LocationInstruction] =
  import LocationInstruction.*

  input.linesIterator.map {
    case s"$name is at $x,$y" =>
      Absolute(name, x.toInt, y.toInt)
    case s"$name is $dx,$dy from $from" =>
      Relative(name, dx.toInt, dy.toInt, from)
    case s"$name is between $a and $b" =>
      Midpoint(name, a, b)
  }.toVector

def part1(locationInstructions: Vector[LocationInstruction]): (Int, Int) =
  import LocationInstruction.*

  def locate(name: String): (Int, Int) =
    locationInstructions.find(i => i.name == name).get match
      case Absolute(_, x, y)         => (x, y)
      case Relative(_, dx, dy, from) => {
        val (x, y) = locate(from)
        (x + dx, y + dy)
      }
      case Midpoint(_, a, b) => {
        val (ax, ay) = locate(a)
        val (bx, by) = locate(b)
        ((ax + bx) / 2, (ay + by) / 2)
      }

  locate("SHOVEL")

def part2(locationInstructions: Vector[LocationInstruction]): (Int, Int) =
  import LocationInstruction.*

  val visited = mutable.HashSet.empty[String]
  def collectNames(name: String): Unit =
    if visited.add(name) then
      for i <- locationInstructions do
        val names = i.names()
        if names.contains(name) then for n <- names do collectNames(n)
  collectNames("X")

  val names = visited.toVector
  val instructions =
    locationInstructions.filter(i => i.names().exists(n => names.contains(n)))
  val (m, n) = (instructions.length, names.length)
  val matrix = Array.fill(m, n + 2)(0.0)

  for (i, row) <- instructions.zipWithIndex do
    i match
      case Absolute(name, x, y) => {
        matrix(row)(names.indexOf(name)) = 1
        matrix(row)(n) = x
        matrix(row)(n + 1) = y
      }
      case Relative(name, dx, dy, from) => {
        matrix(row)(names.indexOf(name)) = 1
        matrix(row)(names.indexOf(from)) = -1
        matrix(row)(n) = dx
        matrix(row)(n + 1) = dy
      }
      case Midpoint(name, a, b) => {
        matrix(row)(names.indexOf(name)) = 2
        matrix(row)(names.indexOf(a)) = -1
        matrix(row)(names.indexOf(b)) = -1
      }

  gaussJordan(m, n, matrix)

  val i = names.indexOf("X")
  (matrix(i)(n).toInt, matrix(i)(n + 1).toInt)

def gaussJordan(m: Int, n: Int, matrix: Array[Array[Double]]) =
  assert(matrix.length == m)
  assert(matrix.forall(row => row.length == n + 2))

  def swap(i1: Int, i2: Int) =
    val tmp = matrix(i1)
    matrix(i1) = matrix(i2)
    matrix(i2) = tmp

  var pivotRow = 0
  for j <- (0 until n) do
    (pivotRow until m).find(i => matrix(i)(j) != 0) match
      case Some(i) => {
        swap(pivotRow, i)
        assert(matrix(pivotRow)(j) != 0)

        val d = matrix(pivotRow)(j)
        for k <- (0 until n + 2) do matrix(pivotRow)(k) /= d
        for k <- (0 until m) if k != pivotRow do
          val f = matrix(k)(j)
          for l <- (0 until n + 2) do matrix(k)(l) -= f * matrix(pivotRow)(l)

        pivotRow += 1
      }
      case None => ()
