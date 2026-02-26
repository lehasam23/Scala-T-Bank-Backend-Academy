package tbank.academy.scala.labyrinths

import cats.effect.IO
import cats.effect.testing.scalatest.AsyncIOSpec
import org.scalatest.OptionValues.convertOptionToValuable
import org.scalatest.flatspec.AsyncFlatSpec
import org.scalatest.matchers.should.Matchers
import tbank.academy.scala.labyrinths.dto.{CellType, Maze, Point}

class SolverSpec extends AsyncFlatSpec with AsyncIOSpec with Matchers {

  val openMaze: Maze = {
    val wallRow  = Vector.fill(5)(CellType.Wall)
    val emptyRow = Vector(CellType.Wall) ++ Vector.fill(3)(CellType.Empty) ++ Vector(CellType.Wall)
    Maze(Vector(wallRow, emptyRow, emptyRow, emptyRow, wallRow))
  }

  val start: Point = Point(1, 1)
  val end: Point   = Point(3, 3)

  val barrierMaze: Maze = {
    val wallRow = Vector.fill(5)(CellType.Wall)
    val row1    = Vector(CellType.Wall, CellType.Empty, CellType.Wall, CellType.Empty, CellType.Wall)
    val row2    = Vector(CellType.Wall, CellType.Empty, CellType.Wall, CellType.Empty, CellType.Wall)
    val row3    = Vector(CellType.Wall, CellType.Empty, CellType.Empty, CellType.Empty, CellType.Wall)
    Maze(Vector(wallRow, row1, row2, row3, wallRow))
  }
  val trappedMaze: Maze = Maze(Vector(
    Vector(CellType.Wall, CellType.Wall, CellType.Wall),
    Vector(CellType.Wall, CellType.Empty, CellType.Wall),
    Vector(CellType.Wall, CellType.Wall, CellType.Wall)
  ))

  "DijkstraSolver" should "find the path in an open maze" in {
    DijkstraSolver.solve[IO](openMaze, start, end).map {
      case Some(value) =>
        val path = value.points
        path.headOption.value shouldBe start
        path.lastOption.value shouldBe end
        path.size shouldBe 5
      case None => fail("Expected to find a way (Some), but returned None")
    }
  }

  it should "find the optimal path around a barrier" in {
    val startB = Point(1, 1)
    val endB   = Point(3, 1)
    DijkstraSolver.solve[IO](barrierMaze, startB, endB).map { result =>
      result shouldBe defined
      result match {
        case Some(value) =>
          val path = value.points
          path.contains(Point(2, 3)) shouldBe true
          path.size should be > 3
        case None => fail("Expected to find a way (Some), but returned None")
      }
    }
  }

  it should "return None if the start point is enclosed by walls" in {
    DijkstraSolver.solve[IO](trappedMaze, Point(1, 1), Point(2, 2)).map { result =>
      result shouldBe empty
    }
  }

  it should "return None if start coordinates refer to a wall" in {
    DijkstraSolver.solve[IO](openMaze, Point(0, 0), end).map { result =>
      result shouldBe empty
    }
  }

  "AStarSolver" should "find the path in an open maze" in {
    AStarSolver.solve[IO](openMaze, start, end).map { result =>
      result shouldBe defined
      result match {
        case Some(value) =>
          val path = value.points
          path.headOption.value shouldBe start
          path.lastOption.value shouldBe end
          path.size shouldBe 5
        case None => fail("Expected to find a way (Some), but returned None")
      }

    }
  }

  it should "find the optimal path around a barrier (same length as Dijkstra)" in {
    val startB = Point(1, 1)
    val endB   = Point(3, 1)
    for {
      astarResult    <- AStarSolver.solve[IO](barrierMaze, startB, endB)
      dijkstraResult <- DijkstraSolver.solve[IO](barrierMaze, startB, endB)
    } yield {
      (astarResult, dijkstraResult) match {
        case (Some(aStarPath), Some(dijkstraPath)) =>
          aStarPath.points.size shouldBe dijkstraPath.points.size
        case _ => fail("Expected to find paths with both algorithms, but one or both returned None")
      }
    }
  }

  it should "return None if the destination is unreachable" in {
    AStarSolver.solve[IO](trappedMaze, Point(1, 1), Point(5, 5)).map { result =>
      result shouldBe empty
    }
  }
}
