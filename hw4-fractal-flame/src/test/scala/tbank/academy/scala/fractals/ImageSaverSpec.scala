package tbank.academy.scala.fractals

import cats.effect.unsafe.implicits.global
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tbank.academy.scala.fractals.image.ImageSaver

import java.awt.image.BufferedImage
import java.nio.file.Files
import javax.imageio.ImageIO

class ImageSaverSpec extends AnyFlatSpec with Matchers {

  "ImageSaver" should "save buffered image to disk" in {
    val tempFile = Files.createTempFile("fractal_test", ".png").toFile
    tempFile.deleteOnExit()
    val path   = tempFile.getAbsolutePath
    val width  = 50
    val height = 50
    val image  = new BufferedImage(width, height, BufferedImage.TYPE_INT_RGB)
    image.setRGB(10, 10, 0xff0000)
    ImageSaver.save(image, path).unsafeRunSync()
    tempFile.exists() shouldBe true
    tempFile.length() should be > 0L
    val readImage = ImageIO.read(tempFile)
    readImage.getWidth shouldBe width
    readImage.getHeight shouldBe height
    readImage.getRGB(10, 10) shouldBe 0xffff0000
  }

  it should "fail gracefully when path is invalid" in {
    val invalidPath = "/sys/root/invalid/directory/test.png"
    val image       = new BufferedImage(10, 10, BufferedImage.TYPE_INT_RGB)
    assertThrows[Exception] {
      ImageSaver.save(image, invalidPath).unsafeRunSync()
    }
  }
}
