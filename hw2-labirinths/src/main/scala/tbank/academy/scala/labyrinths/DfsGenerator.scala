package tbank.academy.scala.labyrinths

import tbank.academy.scala.labyrinths.dto.{Maze, Point}

import scala.annotation.tailrec
import scala.util.Random

object DfsGenerator extends BaseGenerator {

  private case class State(maze: Maze, stack: List[Point], visited: Set[Point])

  override protected def generateImpl(initAfterStart: Maze, startPoint: Point, wd: Int, ht: Int): Maze = {
    val initState = State(initAfterStart, List(startPoint), Set(startPoint))
    solve(initState, wd, ht)
  }

  @tailrec
  private def solve(state: State, width: Int, height: Int): Maze = {
    state.stack match {
      case Nil          => state.maze
      case head :: tail =>
        val neighbors = getNeighbors(head, state.visited, width, height)
        neighbors match {
          case Nil =>
            val nextState = state.copy(stack = tail)
            solve(nextState, width, height)
          case neighbors =>
            val nextNeighbor = neighbors(Random.nextInt(neighbors.length))
            val removeWall   = Point(
              (head.x + nextNeighbor.x) / 2,
              (head.y + nextNeighbor.y) / 2
            )
            val mazeAfter1 = setCell(state.maze, removeWall)
            val mazeAfter2 = setCell(mazeAfter1, nextNeighbor)
            val newState   = state.copy(
              maze = mazeAfter2,
              stack = nextNeighbor :: state.stack,
              visited = state.visited + nextNeighbor
            )
            solve(newState, width, height)
        }
    }
  }

  private def getNeighbors(point: Point, visited: Set[Point], width: Int, height: Int): List[Point] = {
    val candidates = List(
      Point(point.x + 2, point.y),
      Point(point.x - 2, point.y),
      Point(point.x, point.y + 2),
      Point(point.x, point.y - 2)
    )
    candidates.filter(point =>
      point.x < width && point.x > 0 && point.y > 0 && point.y < height && !visited.contains(point)
    )
  }
}
