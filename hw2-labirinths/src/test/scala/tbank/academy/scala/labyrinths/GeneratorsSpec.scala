package tbank.academy.scala.labyrinths

import org.scalatest.OptionValues.convertOptionToValuable
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tbank.academy.scala.labyrinths.dto.CellType

class GeneratorsSpec extends AnyFlatSpec with Matchers {

  "DfsGenerator" should "generate maze of correct dimensions (handling odd adjustment)" in {
    val requestedW = 10
    val requestedH = 10
    val maze       = DfsGenerator.generate(requestedW, requestedH)
    maze.cells.length shouldBe 11
    maze.cells.headOption.map(_.length).value shouldBe 11
  }

  it should "generate a maze containing both walls and empty spaces" in {
    val maze         = DfsGenerator.generate(15, 15)
    val flattenCells = maze.cells.flatten
    flattenCells.contains(CellType.Wall) shouldBe true
    flattenCells.contains(CellType.Empty) shouldBe true
  }

  "PrimaGenerator" should "generate maze of exactly requested odd dimensions" in {
    val requestedW = 15
    val requestedH = 15
    val maze       = PrimaGenerator.generate(requestedW, requestedH)
    maze.cells.length shouldBe 15
    maze.cells.headOption.map(_.length).value shouldBe 15
  }

  it should "ensure the maze is surrounded by walls (borders)" in {
    val width  = 11
    val height = 11
    val maze   = PrimaGenerator.generate(width, height)
    maze.cells.headOption.map(_.forall(_ == CellType.Wall)).value shouldBe true
    maze.cells.lastOption.map(_.forall(_ == CellType.Wall)).value shouldBe true
    maze.cells.forall { row =>
      row.headOption.contains(CellType.Wall) &&
      row.lastOption.contains(CellType.Wall)
    } shouldBe true
  }
}
