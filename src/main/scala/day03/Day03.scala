package day03

import scala.io.Source
import scala.util.Using

@main def main(): Unit =
  val input = Using.resource(Source.fromResource("day03/puzzle.in"))(_.mkString)

  val map = parse(input)

  val start = System.nanoTime()

  println(s"Part 1: ${part1(map)}")
  println(s"Part 2: ${part2(map)}")

  val elapsed = System.nanoTime() - start
  println(s"Elapsed: ${elapsed / 1e9} sec")
  // Elapsed: 29.847972417 sec

def parse(input: String): Vector[String] =
  input.linesIterator.toVector

def part1(map: Vector[String]): Int =
  val h = map.length
  val w = map.head.length

  val isTree: ((Int, Int)) => Boolean = (i, j) =>
    0 <= i && i < h && 0 <= j && j < w && map(i)(j) == '#'

  var squares = 0
  for
    i <- 0 until h
    j <- 0 until w
    d <- 0 to h.min(w)
    if d != 0 && Seq(
      (i, j),
      (i + d, j),
      (i + d, j + d),
      (i, j + d)
    ).forall(isTree)
  do squares += 1

  squares

def part2(map: Vector[String]): Int =
  val h = map.length
  val w = map.head.length

  val isTree: ((Int, Int)) => Boolean = (i, j) =>
    0 <= i && i < h && 0 <= j && j < w && map(i)(j) == '#'

  var squares = 0
  for
    i <- 0 until h
    j <- 0 until w
    di <- -h until h
    dj <- -w until w
    if (di, dj) != (0, 0) && Seq(
      (i, j),
      (i + di, j + dj),
      (i + di + dj, j + dj - di),
      (i + di + dj - di, j + dj - di - dj)
    ).forall(isTree)
  do squares += 1

  assert(squares % 4 == 0)

  squares / 4
