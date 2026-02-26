package tbank.academy.scala.labyrinths

import cats.Applicative
import tbank.academy.scala.labyrinths.dto.{Maze, Path, Point}

object AStarSolver extends Solver {

  override def solve[F[_]: Applicative](maze: Maze, start: Point, end: Point): F[Option[Path]] = {
    val heuristic = (g: Int, p1: Point, p2: Point) => {
      val h = Math.abs(p1.x - p2.x) + Math.abs(p1.y - p2.y)
      g + h
    }
    Applicative[F].pure(
      GraphAlgo.findPathInternal(maze, start, end)(heuristic)
    )
  }
}
