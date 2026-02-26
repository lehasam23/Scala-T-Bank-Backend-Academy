package tbank.academy.scala.fractals.image

import tbank.academy.scala.fractals.render.{Pixel, PixelMatrix}

import java.awt.image.BufferedImage
import scala.math.log10

object ImageProcessor {

  private def pixelToRgb(pixel: Pixel, maxLog: Double, gamma: Double): Int = {
    if (pixel.hitCount <= 0) {
      0
    } else {
      val logCount   = log10(pixel.hitCount.toDouble)
      val maxLogSafe = if (maxLog == 0) 1.0 else maxLog
      val alpha      = logCount / maxLogSafe
      val factor     = math.pow(alpha, 1.0 / gamma)
      val r          = ((pixel.r / pixel.hitCount) * factor * 255).toInt.min(255)
      val g          = ((pixel.g / pixel.hitCount) * factor * 255).toInt.min(255)
      val b          = ((pixel.b / pixel.hitCount) * factor * 255).toInt.min(255)
      (r << 16) | (g << 8) | b
    }
  }

  def process(matrix: PixelMatrix, gamma: Double): BufferedImage = {
    val maxLog = matrix.pixels.foldLeft(0.0) { (acc, pixel) =>
      if (pixel.hitCount > 0) math.max(acc, log10(pixel.hitCount.toDouble)) else acc
    }
    val image = new BufferedImage(matrix.width, matrix.height, BufferedImage.TYPE_INT_RGB)
    for {
      y <- 0 until matrix.height
      x <- 0 until matrix.width
    } {
      val pixel = matrix.pixels(y * matrix.width + x)
      val rgb   = pixelToRgb(pixel, maxLog, gamma)
      image.setRGB(x, y, rgb)
    }
    image
  }
}
