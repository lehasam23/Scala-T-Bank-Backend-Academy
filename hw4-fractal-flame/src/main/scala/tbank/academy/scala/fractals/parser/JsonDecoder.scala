package tbank.academy.scala.fractals.parser

import io.circe.generic.extras.Configuration
import io.circe.generic.extras.semiauto.deriveConfiguredCodec
import io.circe.Codec
import io.circe.generic.semiauto.deriveCodec
import tbank.academy.scala.fractals.domain.AffineTransformation

case class TransformationConfig(name: String, weight: Double)

object TransformationConfig {
  implicit val codec: Codec[TransformationConfig] = deriveCodec
}

case class AffineParamConfig(a: Double, b: Double, c: Double, d: Double, e: Double, f: Double) {}

object AffineParamConfig {
  implicit val codec: Codec[AffineParamConfig] = deriveCodec
}

case class SizeConfig(width: Int, height: Int)

object SizeConfig {
  implicit val codec: Codec[SizeConfig] = deriveCodec
}

case class FractalConfig(
    size: Option[SizeConfig],
    iterationCount: Option[Int],
    outputPath: Option[String],
    threads: Option[Int],
    seed: Option[Long],
    functions: Option[List[TransformationConfig]],
    affineParams: Option[List[AffineParamConfig]],
    gamma: Option[Double],
    symmetryLevel: Option[Int]
)

object FractalConfig {
  implicit val customConfig: Configuration = Configuration.default.withSnakeCaseMemberNames
  implicit val codec: Codec[FractalConfig] = deriveConfiguredCodec
}

case class AppConfig(
    width: Int,
    height: Int,
    seed: Long,
    iterationCount: Int,
    outputPath: String,
    threadCount: Int,
    affineTransformations: List[AffineTransformation],
    variations: List[TransformationConfig],
    gamma: Double,
    symmetryLevel: Int
)

object AppConfig {
  implicit val codec: Codec[AppConfig] = deriveCodec
}
