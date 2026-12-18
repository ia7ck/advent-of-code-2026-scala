package day09

import scala.io.Source
import scala.util.Using

@main def main() =
  val input = Using.resource(Source.fromResource("day09/puzzle.in"))(_.mkString)

  println(s"Part 1: ${part1(parse(input))}")
  println(s"Part 2: ${part2(parse(input))}")

type Board = Array[Array[Tile]]

def parse(input: String): Board =
  input.linesIterator.map(line => line.map(Tile.fromChar).toArray).toArray

def part1(board: Board): Long =
  def tileAt(i: Int, j: Int): Tile =
    if board.indices.contains(i) && board(i).indices.contains(j) then
      board(i)(j)
    else Tile.Obstruction

  var updated = true
  while updated do
    updated = false
    for
      i <- board.indices
      j <- board(i).indices
      if board(i)(j).isUnknown
      tile <- deduceTile(
        tileAt(i - 1, j),
        tileAt(i + 1, j),
        tileAt(i, j - 1),
        tileAt(i, j + 1)
      )
    do
      board(i)(j) = tile
      updated = true

  var printTime = 0L
  for
    i <- board.indices
    j <- board(i).indices
  do
    val positionFactor = 1 + i + 1000 * j
    printTime += board(i)(j).basePrintTime * positionFactor

  printTime

def part2(board: Board): Long = ???

def deduceTile(up: Tile, down: Tile, left: Tile, right: Tile): Option[Tile] =
  import Direction.*
  import Connection.*

  (
    up.connection(Down),
    down.connection(Up),
    left.connection(Right),
    right.connection(Left)
  ) match
    case (
          Connected,
          Connected,
          Disconnected | Unknown,
          Disconnected | Unknown
        ) | (
          Connected | Unknown,
          Connected | Unknown,
          Disconnected,
          Disconnected
        ) =>
      Some(Tile.UpDown)
    case (
          Disconnected | Unknown,
          Disconnected | Unknown,
          Connected,
          Connected
        ) | (
          Disconnected,
          Disconnected,
          Connected | Unknown,
          Connected | Unknown
        ) =>
      Some(Tile.LeftRight)
    case (
          Disconnected | Unknown,
          Connected,
          Disconnected | Unknown,
          Connected
        ) | (
          Disconnected,
          Connected | Unknown,
          Disconnected,
          Connected | Unknown
        ) =>
      Some(Tile.DownRight)
    case (
          Disconnected | Unknown,
          Connected,
          Connected,
          Disconnected | Unknown
        ) | (
          Disconnected,
          Connected | Unknown,
          Connected | Unknown,
          Disconnected
        ) =>
      Some(Tile.DownLeft)
    case (
          Connected,
          Disconnected | Unknown,
          Disconnected | Unknown,
          Connected
        ) | (
          Connected | Unknown,
          Disconnected,
          Disconnected,
          Connected | Unknown
        ) =>
      Some(Tile.UpRight)
    case (
          Connected,
          Disconnected | Unknown,
          Connected,
          Disconnected | Unknown
        ) | (
          Connected | Unknown,
          Disconnected,
          Connected | Unknown,
          Disconnected
        ) =>
      Some(Tile.UpLeft)
    case (u, d, l, r)
        if List(u, d, l, r).count(_ == Connected) <= 1 &&
          List(u, d, l, r).count(_ == Disconnected) <= 1 =>
      None
    case _ => ???

enum Tile(val char: Char, val basePrintTime: Int):
  // format: off
  case Obstruction extends Tile('#',  0)
  case Damaged     extends Tile('.',  0)
  case UpDown      extends Tile('|',  2)
  case LeftRight   extends Tile('-',  3)
  case DownRight   extends Tile('F',  5)
  case DownLeft    extends Tile('7',  7)
  case UpRight     extends Tile('L', 11)
  case UpLeft      extends Tile('J', 13)
  // format: on

  def isUnknown: Boolean = this == Tile.Damaged

  def connection(dir: Direction): Connection =
    import Direction.*
    import Connection.*

    this match
      case Damaged     => Unknown
      case Obstruction => Disconnected
      case _           =>
        val directions = this match
          case UpDown    => Set(Up, Down)
          case LeftRight => Set(Left, Right)
          case DownRight => Set(Down, Right)
          case DownLeft  => Set(Down, Left)
          case UpRight   => Set(Up, Right)
          case UpLeft    => Set(Up, Left)
          case _         => Set.empty

        if directions.contains(dir) then Connected else Disconnected

object Tile:
  def fromChar(c: Char): Tile =
    values.find(_.char == c).get

enum Direction:
  case Up
  case Down
  case Left
  case Right

enum Connection:
  case Connected
  case Disconnected
  case Unknown
