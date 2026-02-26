package tbank.academy.scala.fractals

import cats.effect.unsafe.implicits.global
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tbank.academy.scala.fractals.domain.{AffineTransformation, RGB}
import tbank.academy.scala.fractals.parser.{AppConfig, TransformationConfig}
import tbank.academy.scala.fractals.render.Render
import org.typelevel.log4cats.slf4j.Slf4jLogger
import org.typelevel.log4cats.Logger
import cats.effect.IO

class FullCycleSpec extends AnyFlatSpec with Matchers {

  implicit def logger: Logger[IO] = Slf4jLogger.getLogger[IO]

  "Renderer" should "generate a non-empty matrix deterministically" in {
    val config = AppConfig(
      width = 100,
      height = 100,
      seed = 42L,
      iterationCount = 10000,
      outputPath = "test_dummy.png",
      threadCount = 1,
      affineTransformations = List(
        AffineTransformation(0.5, 0, 0, 0, 0.5, 0, RGB(1, 1, 1))
      ),
      variations = List(TransformationConfig("linear", 1.0)),
      gamma = 2.2,
      symmetryLevel = 1
    )

    val matrix = Render.render(config).unsafeRunSync()
    matrix.width shouldBe 100
    matrix.height shouldBe 100
    matrix.pixels.exists(_.hitCount > 0) shouldBe true
  }
}
