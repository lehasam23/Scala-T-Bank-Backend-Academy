package tbank.academy.scala.labyrinths

import tbank.academy.scala.labyrinths.dto.{CellType, Maze, Path, Point}

object MazeUtils {

  def renderMaze(maze: Maze, path: Option[Path], unicode: Boolean): String = {
    val pathPoint = path.map(_.points.toSet).getOrElse(Set.empty)
    val wallChar  = if (unicode) '█' else '#'
    val startChar = if (unicode) '◎' else 'O'
    val endChar   = if (unicode) '★' else 'X'
    val pathChar  = if (unicode) '·' else '.'
    val rows      = for {
      (row, y) <- maze.cells.zipWithIndex
    } yield {
      val line = for {
        (cell, x) <- row.zipWithIndex
      } yield {
        val point = Point(x, y)
        cell match {
          case CellType.Start => startChar
          case CellType.End   => endChar
          case CellType.Wall  => wallChar
          case _              =>
            if (pathPoint.contains(point)) pathChar else ' '
        }
      }
      line.mkString
    }
    rows.mkString("\n")
  }

  def parseMaze(lines: List[String]): Maze = {
    val cells = lines.toVector.map(line =>
      line.toVector.map {
        case '#' => CellType.Wall
        case 'O' => CellType.Start
        case 'X' => CellType.End
        case _   => CellType.Empty
      }
    )
    Maze(cells)
  }

  def setCell(maze: Maze, p: Point, cellType: CellType): Maze = {
    if (maze.cells.indices.contains(p.y) && maze.cells(p.y).indices.contains(p.x)) {
      maze.copy(
        cells = maze.cells.updated(p.y, maze.cells(p.y).updated(p.x, cellType))
      )
    } else {
      maze
    }
  }
}
