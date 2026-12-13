package day04

import scala.io.Source
import scala.util.Using

@main def main(): Unit =
  val input = Using.resource(Source.fromResource("day04/puzzle.in"))(_.mkString)

  val barcodePatterns = parse(input)

  println(s"Part 1: ${part1(barcodePatterns)}")
  println(s"Part 2: ${part2(barcodePatterns)}")

def parse(input: String): Vector[String] =
  input.linesIterator.toVector

def part1(barcodePatterns: Vector[String]): Int =
  assert(barcodePatterns.forall(b => b.length <= 10))

  barcodePatterns.map(minInstructionCount).sum

def minInstructionCount(pattern: String): Int =
  Iterator
    .from(1)
    .flatMap(n => findInstructions(n, pattern))
    .map(inst => inst.length)
    .next()

def findInstructions(n: Int, pattern: String): Option[String] =
  enumerateInstructions(n).find(inst => matchesBarcode(inst, pattern))

def enumerateInstructions(n: Int): Iterator[String] =
  if n == 0 then Iterator("")
  else
    enumerateInstructions(n - 1).flatMap: prefix =>
      "roygbv".iterator.map(prefix + _)

def matchesBarcode(instruction: String, pattern: String): Boolean =
  val produced = Iterator.continually(instruction).flatten
  produced.zip(pattern.iterator).forall((a, b) => a == b || b == '?')

def part2(barcodePatterns: Vector[String]): Int =
  val pattern = barcodePatterns.mkString
  (1 to pattern.length)
    .find(w =>
      val g = pattern.grouped(w).toVector
      (0 until w).forall(j =>
        (0 until g.length)
          .flatMap(i =>
            g(i).lift(j) match
              case None | Some('?') => None
              case Some(c)          => Some(c)
          )
          .toSet
          .size <= 1
      )
    )
    .get
