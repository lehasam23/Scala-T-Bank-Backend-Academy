package tbank.academy.scala.labyrinths

import cats.Applicative
import tbank.academy.scala.labyrinths.dto.{Maze, Path, Point}

object DijkstraSolver extends Solver {

  override def solve[F[_]: Applicative](maze: Maze, start: Point, end: Point): F[Option[Path]] = {
    val heuristic = (g: Int, _: Point, _: Point) => g
    Applicative[F].pure(
      GraphAlgo.findPathInternal(maze, start, end)(heuristic)
    )
  }
}
