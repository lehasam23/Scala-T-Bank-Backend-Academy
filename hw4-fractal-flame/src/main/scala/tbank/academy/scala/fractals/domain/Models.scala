package tbank.academy.scala.fractals.domain

import io.circe.Codec
import io.circe.generic.semiauto.deriveCodec

case class Point(x: Double, y: Double)

case class RGB(r: Double, g: Double, b: Double) {

  def blend(other: RGB): RGB = {
    RGB((r + other.r) / 2, (g + other.g) / 2, (b + other.b) / 2)
  }
}

object RGB {
  implicit val codec: Codec[RGB] = deriveCodec
}

case class AffineTransformation(
    a: Double,
    b: Double,
    c: Double,
    d: Double,
    e: Double,
    f: Double,
    color: RGB
) {
  def apply(p: Point): Point = {
    Point(
      a * p.x + b * p.y + c,
      d * p.x + e * p.y + f
    )
  }
}

object AffineTransformation {
  implicit val codec: Codec[AffineTransformation] = deriveCodec
}

case class Rect(x: Double, y: Double, width: Double, height: Double) {
  def contains(p: Point): Boolean = {
    p.x >= x && p.x <= x + width && p.y >= y && p.y <= y + height
  }
}
