package day05

import scala.io.Source
import scala.util.Using

import scala.collection.mutable

@main def main(): Unit =
  val input = Using.resource(Source.fromResource("day05/puzzle.in"))(_.mkString)

  val buttons = parse(input)

  println(s"Part 1: ${part1(buttons)}")
  println(s"Part 2: ${part2(buttons)}")

def parse(input: String): Vector[Button] =
  input.stripTrailing
    .split(" ")
    .map {
      case s"[*$a]"    => Button.Multiply(a.toInt)
      case s"[/$a]"    => Button.Divide(a.toInt)
      case s"[$a->$b]" => Button.Replace(a.toInt, b.toInt)
      case "[oct]"     => Button.Octal
      case "[bksp]"    => Button.Backspace
      case s"[$a]"     => Button.Append(a.toInt)
    }
    .toVector

def part1(buttons: Vector[Button]): Int =
  val buttonSeqs = (0 to 3).flatMap(n => enumerateButtons(n, buttons))

  val reachable = buttonSeqs.map(evaluate)

  reachable.distinct.sum

enum Button:
  case Append(a: Int)
  case Multiply(a: Int)
  case Divide(a: Int)
  case Replace(a: Int, b: Int)
  case Octal
  case Backspace

  def press(value: Int): Int = this match
    case Append(a)     => value * 10 + a
    case Multiply(a)   => value * a
    case Divide(a)     => value / a
    case Replace(a, b) => value.toString.replace(a.toString, b.toString).toInt
    case Octal         => value.toOctalString.toInt
    case Backspace     => value / 10

  def pressSafely(value: Int): Int =
    val next = press(value)
    if next <= 9999 then next else value

def evaluate(buttons: Vector[Button]): Int =
  buttons.foldLeft(0)((acc, b) => b.press(acc))

def enumerateButtons(
    n: Int,
    buttons: Vector[Button]
): Iterator[Vector[Button]] =
  if n == 0 then Iterator(Vector.empty)
  else
    for
      bs <- enumerateButtons(n - 1, buttons)
      b <- buttons
    yield bs :+ b

def part2(buttons: Vector[Button]): Int =
  val reachable = mutable.Set(0)
  val queue = mutable.Queue(0)
  while queue.nonEmpty do
    val u = queue.dequeue()
    for b <- buttons do
      val v = b.pressSafely(u)
      if reachable.add(v) then queue.enqueue(v)
  reachable.sum
