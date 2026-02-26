package tbank.academy.scala.labyrinths

import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tbank.academy.scala.labyrinths.dto.{CellType, Maze, Path, Point}

class MazeUtilsSpec extends AnyFlatSpec with Matchers with OptionValues {

  val sampleMazeStr: String =
    """#####
      |#O .#
      |#. X#
      |#####""".stripMargin

  "MazeUtils" should "correctly parse a string into a Maze object" in {
    val lines = sampleMazeStr.split("\n").toList
    val maze  = MazeUtils.parseMaze(lines)
    maze.cells.length shouldBe 4
    maze.cells.headOption.map(_.length).value shouldBe 5
    maze.cells(1)(1) shouldBe CellType.Start
    maze.cells(2)(3) shouldBe CellType.End
    maze.cells(1)(3) shouldBe CellType.Empty
    maze.cells(0)(0) shouldBe CellType.Wall
  }

  it should "correctly render a maze back to string" in {
    val lines          = sampleMazeStr.split("\n").toList
    val maze           = MazeUtils.parseMaze(lines)
    val rendered       = MazeUtils.renderMaze(maze, None, unicode = false)
    val expectedRender =
      """#####
        |#O  #
        |#  X#
        |#####""".stripMargin
    rendered shouldBe expectedRender
  }

  it should "render the path correctly with Start and End points preserved" in {
    val lines            = sampleMazeStr.split("\n").toList
    val maze             = MazeUtils.parseMaze(lines)
    val path             = Path(List(Point(1, 1), Point(2, 1), Point(2, 2), Point(3, 2)))
    val rendered         = MazeUtils.renderMaze(maze, Some(path), unicode = false)
    val expectedWithPath =
      """#####
        |#O. #
        |# .X#
        |#####""".stripMargin
    rendered shouldBe expectedWithPath
  }

  private val testMaze: Maze = Maze(Vector(
    Vector(CellType.Wall, CellType.Wall, CellType.Wall),
    Vector(CellType.Wall, CellType.Start, CellType.Wall),
    Vector(CellType.Wall, CellType.Empty, CellType.Wall),
    Vector(CellType.Wall, CellType.End, CellType.Wall),
    Vector(CellType.Wall, CellType.Wall, CellType.Wall)
  ))

  private val testPath: Some[Path] = Some(Path(List(Point(1, 1), Point(1, 2), Point(1, 3))))

  it should "render with standard ASCII characters when unicode is false" in {
    val rendered = MazeUtils.renderMaze(testMaze, testPath, unicode = false)

    val expected =
      """###
        |#O#
        |#.#
        |#X#
        |###""".stripMargin

    rendered shouldBe expected
  }

  it should "render with Unicode characters when unicode is true" in {
    val rendered = MazeUtils.renderMaze(testMaze, testPath, unicode = true)

    val expected =
      """███
        |█◎█
        |█·█
        |█★█
        |███""".stripMargin

    rendered shouldBe expected
  }

  it should "render correct characters with unicode=true and NO path" in {
    val rendered = MazeUtils.renderMaze(testMaze, None, unicode = true)

    val expected =
      """███
        |█◎█
        |█ █
        |█★█
        |███""".stripMargin

    rendered shouldBe expected
  }
}
