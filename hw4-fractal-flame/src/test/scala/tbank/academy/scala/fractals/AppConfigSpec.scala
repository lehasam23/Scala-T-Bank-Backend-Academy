package tbank.academy.scala.fractals

import io.circe.syntax._
import io.circe.parser.decode
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tbank.academy.scala.fractals.domain.{AffineTransformation, RGB}
import tbank.academy.scala.fractals.parser.{AppConfig, TransformationConfig}

class AppConfigSpec extends AnyFlatSpec with Matchers {

  "AppConfig" should "encode and decode back correctly (Round Trip)" in {
    val originalConfig = AppConfig(
      width = 1920,
      height = 1080,
      seed = 999L,
      iterationCount = 5000,
      outputPath = "result.png",
      threadCount = 4,
      affineTransformations = List(
        AffineTransformation(1.0, 0.0, 0.5, 0.0, 1.0, 0.5, RGB(0.1, 0.2, 0.3)),
        AffineTransformation(0.5, 0.0, -0.5, 0.0, 0.5, -0.5, RGB(0.9, 0.8, 0.7))
      ),
      variations = List(
        TransformationConfig("swirl", 0.8),
        TransformationConfig("linear", 0.2)
      ),
      gamma = 2.2,
      symmetryLevel = 2
    )
    val json          = originalConfig.asJson
    val decodedResult = decode[AppConfig](json.noSpaces)
    decodedResult shouldBe Right(originalConfig)
  }
}
