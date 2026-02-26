package tbank.academy.scala.fractals

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tbank.academy.scala.fractals.domain.{AffineTransformation, Point, RGB, Variation}

class MathSpec extends AnyFlatSpec with Matchers {

  "AffineTransformation" should "correctly transform coordinates (Scaling)" in {
    val transform = AffineTransformation(0.5, 0, 0, 0, 0.5, 0, RGB(0, 0, 0))
    val p         = Point(10.0, 20.0)
    val result    = transform(p)
    result.x shouldBe 5.0
    result.y shouldBe 10.0
  }

  it should "correctly transform coordinates (Translation)" in {
    val transform = AffineTransformation(1.0, 0, 1.0, 0, 1.0, 2.0, RGB(0, 0, 0))
    val p         = Point(10.0, 20.0)
    val result    = transform(p)
    result.x shouldBe 11.0
    result.y shouldBe 22.0
  }

  "Variation" should "support Linear transformation" in {
    val linear = Variation.fromString("linear") match {
      case Some(value) => value
      case None        => fail("Failed to retrieve Linear variation")
    }
    val p = Point(123.45, 67.89)
    linear(p) shouldBe p
  }

  it should "support Swirl transformation" in {
    val swirl = Variation.fromString("swirl") match {
      case Some(value) => value
      case None        => fail("Failed to retrieve Swirl variation")
    }
    val p      = Point(0, 1)
    val result = swirl(p)
    result.x shouldBe -math.cos(1.0) +- 0.0001
    result.y shouldBe math.sin(1.0) +- 0.0001
  }
}
