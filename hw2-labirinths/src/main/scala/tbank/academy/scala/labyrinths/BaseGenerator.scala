package tbank.academy.scala.labyrinths

import tbank.academy.scala.labyrinths.dto.{CellType, Maze, Point}

import scala.util.Random

trait BaseGenerator extends Generator {
  protected def setCell(maze: Maze, point: Point): Maze = {
    maze.copy(cells = maze.cells.updated(point.y, maze.cells(point.y).updated(point.x, CellType.Empty)))
  }

  override def generate(width: Int, height: Int): Maze = {
    val wd             = if (width % 2 == 0) width + 1 else width
    val ht             = if (height % 2 == 0) height + 1 else height
    val init           = Maze(Vector.fill(ht)(Vector.fill(wd)(CellType.Wall)))
    val startX         = Random.nextInt(wd / 2) * 2 + 1
    val startY         = Random.nextInt(ht / 2) * 2 + 1
    val startPoint     = Point(startX, startY)
    val initAfterStart = setCell(init, startPoint)
    generateImpl(initAfterStart, startPoint, wd, ht)
  }

  protected def generateImpl(initAfterStart: Maze, startPoint: Point, wd: Int, ht: Int): Maze
}
