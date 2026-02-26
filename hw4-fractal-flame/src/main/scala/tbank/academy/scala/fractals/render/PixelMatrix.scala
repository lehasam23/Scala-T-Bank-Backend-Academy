package tbank.academy.scala.fractals.render

import tbank.academy.scala.fractals.domain.RGB

case class Pixel(r: Double, g: Double, b: Double, hitCount: Long) {

  def hit(color: RGB): Pixel = {
    copy(
      r = r + color.r,
      g = g + color.g,
      b = b + color.b,
      hitCount = hitCount + 1
    )
  }
}

object Pixel {
  val Empty: Pixel = Pixel(0, 0, 0, 0)
}

case class PixelMatrix(width: Int, height: Int, pixels: Vector[Pixel]) { self =>
  def hit(x: Int, y: Int, color: RGB): PixelMatrix = {
    if (x < 0 || x >= width || y < 0 || y >= height) {
      self
    } else {
      val index    = y * width + x
      val oldPixel = pixels(index)
      val newPixel = oldPixel.hit(color)
      copy(pixels = pixels.updated(index, newPixel))
    }
  }

  def merge(other: PixelMatrix): PixelMatrix = {
    val mergedPixels = pixels.zip(other.pixels).map { case (p1, p2) =>
      Pixel(
        r = p1.r + p2.r,
        g = p1.g + p2.g,
        b = p1.b + p2.b,
        hitCount = p1.hitCount + p2.hitCount
      )
    }
    copy(pixels = mergedPixels)
  }
}

object PixelMatrix {
  def create(width: Int, height: Int): PixelMatrix = {
    val size = width * height
    PixelMatrix(width, height, Vector.fill(size)(Pixel.Empty))
  }
}
