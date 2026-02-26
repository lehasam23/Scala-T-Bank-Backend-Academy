package tbank.academy.scala.labyrinths

import tbank.academy.scala.labyrinths.dto.{CellType, Maze, Path, Point}

import scala.annotation.tailrec

object GraphAlgo {

  private case class State(
      distances: Map[Point, Int],
      previous: Map[Point, Point],
      unvisited: Set[Point]
  )

  def findPathInternal(
      maze: Maze,
      start: Point,
      end: Point
  )(calculateCost: (Int, Point, Point) => Int): Option[Path] = {
    val allWalkablePoints: Set[Point] = (for {
      (row, y)  <- maze.cells.zipWithIndex
      (cell, x) <- row.zipWithIndex
      if cell != CellType.Wall
    } yield Point(x, y)).toSet
    if (!allWalkablePoints.contains(start) || !allWalkablePoints.contains(end)) None
    else {
      val initialDistances = Map(start -> 0)
      val initialState     = State(
        distances = initialDistances,
        previous = Map.empty[Point, Point],
        unvisited = allWalkablePoints
      )
      val finalPreviousMap = solveLoop(initialState, end, maze, calculateCost)
      reconstructPath(finalPreviousMap, start, end)
    }
  }

  @tailrec
  private def solveLoop(
      currentState: State,
      end: Point,
      maze: Maze,
      costFn: (Int, Point, Point) => Int
  ): Map[Point, Point] = {
    if (currentState.unvisited.isEmpty) currentState.previous
    else {
      val u = currentState.unvisited.minBy { p =>
        val g = currentState.distances.getOrElse(p, Int.MaxValue)
        if (g == Int.MaxValue) {
          g
        } else {
          costFn(g, end, p)
        }
      }
      val distToU = currentState.distances.getOrElse(u, Int.MaxValue)
      if (u == end || distToU == Int.MaxValue) {
        currentState.previous
      } else {
        val newUnvisited               = currentState.unvisited - u
        val neighbors                  = getNeighbors(u, maze).filter(newUnvisited.contains)
        val (newDistance, newPrevious) = neighbors.foldLeft((currentState.distances, currentState.previous)) {
          case ((currentDist, currentPrev), neighbor) =>
            val newDist = distToU + 1
            if (newDist < currentDist.getOrElse(neighbor, Int.MaxValue)) {
              (currentDist + (neighbor -> newDist), currentPrev + (neighbor -> u))
            } else {
              (currentDist, currentPrev)
            }
        }
        solveLoop(State(newDistance, newPrevious, newUnvisited), end, maze, costFn)
      }
    }
  }

  private def getNeighbors(p: Point, maze: Maze): Seq[Point] = {
    Seq(Point(p.x + 1, p.y), Point(p.x - 1, p.y), Point(p.x, p.y - 1), Point(p.x, p.y + 1)).filter { case Point(x, y) =>
      maze.cells.indices.contains(y) && maze.cells(y).indices.contains(x) && maze.cells(y)(x) != CellType.Wall
    }
  }

  @tailrec
  private def reconstructPath(
      previous: Map[Point, Point],
      start: Point,
      current: Point,
      acc: List[Point] = Nil
  ): Option[Path] = {
    if (current == start) Some(Path(start :: acc))
    else
      previous.get(current) match {
        case Some(value) => reconstructPath(previous, start, value, current :: acc)
        case None        => None
      }
  }
}
