package tbank.academy.scala.labyrinths

import cats.Applicative
import tbank.academy.scala.labyrinths.dto.{Maze, Path, Point}

trait Solver {
  def solve[F[_]: Applicative](maze: Maze, start: Point, end: Point): F[Option[Path]]
}
