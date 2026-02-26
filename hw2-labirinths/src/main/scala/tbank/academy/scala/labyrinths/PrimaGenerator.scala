package tbank.academy.scala.labyrinths

import tbank.academy.scala.labyrinths.dto.CellType.Wall
import tbank.academy.scala.labyrinths.dto.{Maze, Point}

import scala.annotation.tailrec
import scala.util.Random

object PrimaGenerator extends BaseGenerator {

  private case class State(maze: Maze, frontier: Set[Point])

  override protected def generateImpl(initAfterStart: Maze, startPoint: Point, wd: Int, ht: Int): Maze = {
    val frontier  = getFrontierWalls(initAfterStart, startPoint, wd, ht)
    val initState = State(initAfterStart, frontier)
    solve(initState, wd, ht)
  }

  @tailrec
  private def solve(state: State, width: Int, height: Int): Maze = {
    state.frontier.toVector match {
      case frontier if frontier.isEmpty => state.maze
      case frontier                     =>
        val wall        = frontier(Random.nextInt(frontier.length))
        val newFrontier = state.frontier - wall
        val newRoom     = findNewRoom(state.maze, wall, width, height)
        newRoom match {
          case None       => solve(state.copy(frontier = newFrontier), width, height)
          case Some(room) =>
            val mazeAfter1     = setCell(state.maze, wall)
            val mazeAfter2     = setCell(mazeAfter1, room)
            val newWalls       = getFrontierWalls(mazeAfter2, room, width, height)
            val updateFrontier = newFrontier ++ newWalls
            solve(State(mazeAfter2, updateFrontier), width, height)
        }
    }
  }

  private def getFrontierWalls(maze: Maze, point: Point, width: Int, height: Int): Set[Point] = {
    val candidates = Set(
      Point(point.x + 1, point.y),
      Point(point.x - 1, point.y),
      Point(point.x, point.y + 1),
      Point(point.x, point.y - 1)
    )
    candidates.filter(point =>
      isWall(maze, width, height, point)
    )
  }

  private def isWall(maze: Maze, width: Int, height: Int, point: Point): Boolean = {
    point.x > 0 && point.y > 0 && point.x < width && point.y < height && maze.cells(point.y)(point.x) == Wall
  }

  private def findNewRoom(maze: Maze, wall: Point, width: Int, height: Int): Option[Point] = {
    val (room1, room2) = {
      if (wall.x % 2 != 0) (Point(wall.x, wall.y - 1), Point(wall.x, wall.y + 1))
      else (Point(wall.x - 1, wall.y), Point(wall.x + 1, wall.y))
    }
    val room1IsWall = isWall(maze, width, height, room1)
    val room2IsWall = isWall(maze, width, height, room2)
    (room1IsWall, room2IsWall) match {
      case (true, false) => Some(room1)
      case (false, true) => Some(room2)
      case _             => None
    }
  }
}
