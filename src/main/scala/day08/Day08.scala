package day08

import scala.io.Source
import scala.util.Using

import scala.collection.mutable

@main def main() =
  val input = Using.resource(Source.fromResource("day08/puzzle.in"))(_.mkString)

  val (seed, password) = parse(input)

  println(s"Part 1: ${part1(seed, password)}")
  println(s"Part 2: ${part2(seed, password)}")

case class Password(
    // 0-indexed
    start: Int,
    length: Int
)

def parse(input: String): (String, Password) =
  val lines = input.linesIterator.toVector

  val seed = lines(0) match
    case s"Seed: $seed" => seed
  val start = lines(1) match
    case s"Password start: $start" => start.toInt
  val length = lines(2) match
    case s"Password length: $length" => length.toInt

  (seed, Password(start - 1, length))

def part1(seed: String, password: Password): String =
  var acc = seed
  var step = 1
  while acc.length < password.start + password.length do
    acc = extend(step, acc)
    step += 1

  acc.slice(password.start, password.start + password.length)

// step: 1, 2, ...
def extend(step: Int, string: String): String =
  val sub = string.slice(step - 1, (step - 1) * 2 + 1)
  string + sub.reverse

def part2(seed: String, password: Password): String =
  def length(step: Int): Long =
    seed.length.toLong + step.toLong * (step.toLong + 1) / 2

  def charAt(i: Long): Char =
    if i < seed.length.toLong then seed(i.toInt)
    else
      val k = Iterator.from(1).find(step => length(step) > i).get
      // [k - 1, 2k - 1) -> reverse -> [length(k - 1), length(k))
      charAt((k - 1) + (length(k) - i - 1))

  val start = password.start + 100000000000000L
  (start until (start + password.length.toLong)).map(charAt).mkString
