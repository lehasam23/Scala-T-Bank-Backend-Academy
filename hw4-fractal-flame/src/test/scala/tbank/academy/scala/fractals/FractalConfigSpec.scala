package tbank.academy.scala.fractals

import io.circe.syntax._
import io.circe.parser.decode
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tbank.academy.scala.fractals.parser.{AffineParamConfig, FractalConfig, SizeConfig, TransformationConfig}

class FractalConfigSpec extends AnyFlatSpec with Matchers {

  "FractalConfig" should "encode object to JSON with snake_case keys correctly" in {
    val config = FractalConfig(
      size = Some(SizeConfig(1920, 1080)),
      iterationCount = Some(500000),
      outputPath = Some("result.png"),
      threads = Some(4),
      seed = Some(12345L),
      functions = Some(List(
        TransformationConfig("swirl", 1.0)
      )),
      affineParams = Some(List(
        AffineParamConfig(1, 0, 0, 0, 1, 0)
      )),
      gamma = Some(2.2),
      symmetryLevel = Some(2)
    )
    val json       = config.asJson
    val jsonString = json.noSpaces
    jsonString should include("\"iteration_count\":500000")
    jsonString should include("\"output_path\":\"result.png\"")
    jsonString should include("\"symmetry_level\":2")
    jsonString should include("\"width\":1920")
    jsonString should include("\"name\":\"swirl\"")
    decode[FractalConfig](jsonString) shouldBe Right(config)
  }
}
