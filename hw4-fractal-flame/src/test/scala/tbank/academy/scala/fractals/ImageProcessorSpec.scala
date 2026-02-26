package tbank.academy.scala.fractals

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tbank.academy.scala.fractals.domain.RGB
import tbank.academy.scala.fractals.image.ImageProcessor
import tbank.academy.scala.fractals.render.{Pixel, PixelMatrix}

import java.awt.Color

class ImageProcessorSpec extends AnyFlatSpec with Matchers {

  "ImageProcessor" should "convert empty matrix to a fully black image" in {
    val width       = 10
    val height      = 10
    val emptyMatrix = PixelMatrix.create(width, height)
    val image       = ImageProcessor.process(emptyMatrix, gamma = 2.2)
    image.getWidth shouldBe width
    image.getHeight shouldBe height
    val pixelColor = image.getRGB(5, 5)
    (pixelColor & 0xffffff) shouldBe 0
  }

  it should "correctly color a pixel with hits" in {
    val width           = 10
    val height          = 10
    val matrix          = PixelMatrix.create(width, height)
    val _               = RGB(1.0, 0.0, 0.0)
    val hitPixel        = Pixel(r = 255.0, g = 0.0, b = 0.0, hitCount = 100)
    val index           = 5 * width + 5
    val newPixels       = matrix.pixels.updated(index, hitPixel)
    val populatedMatrix = matrix.copy(pixels = newPixels)
    val image           = ImageProcessor.process(populatedMatrix, gamma = 2.2)
    val rgbInt          = image.getRGB(5, 5)
    val color           = new Color(rgbInt)
    color.getRed should be > 0
    color.getGreen shouldBe 0
    color.getBlue shouldBe 0
  }
}
