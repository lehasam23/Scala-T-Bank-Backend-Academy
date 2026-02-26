package tbank.academy.scala.fractals

import io.circe.syntax._
import io.circe.parser.decode
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tbank.academy.scala.fractals.parser.AffineParamConfig

class AffineParamConfigSpec extends AnyFlatSpec with Matchers {

  "AffineParamConfig" should "encode and decode back correctly (Round Trip)" in {
    val originalConfig = AffineParamConfig(
      a = 1.5,
      b = -0.5,
      c = 0.0,
      d = 10.0,
      e = 2.2,
      f = -3.0
    )
    val json          = originalConfig.asJson
    val decodedResult = decode[AffineParamConfig](json.noSpaces)
    decodedResult shouldBe Right(originalConfig)
  }

  it should "generate correct JSON string structure" in {
    val config     = AffineParamConfig(1.0, 2.0, 3.0, 4.0, 5.0, 6.0)
    val jsonString = config.asJson.noSpaces
    jsonString should include("\"a\":1.0")
    jsonString should include("\"f\":6.0")
  }
}
