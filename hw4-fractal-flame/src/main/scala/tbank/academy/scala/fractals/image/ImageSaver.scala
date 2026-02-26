package tbank.academy.scala.fractals.image

import cats.effect.IO
import cats.effect.kernel.Resource
import tbank.academy.scala.fractals.exceptions.{FailWriteImage, IllegalArgumentException}

import java.awt.image.BufferedImage
import java.io.OutputStream
import java.nio.file.{Files, Paths}
import javax.imageio.ImageIO

object ImageSaver {

  def save(image: BufferedImage, path: String, format: String = "png"): IO[Unit] = {
    val streamResource: Resource[IO, OutputStream] = Resource.fromAutoCloseable(
      IO.blocking(Files.newOutputStream(Paths.get(path)))
    )
    streamResource.use { outputStream =>
      IO.blocking(ImageIO.write(image, format, outputStream)).flatMap {
        case true => IO.unit
        case _    => IO.raiseError(FailWriteImage(s"Failed to write image to $path"))
      }
    }.adaptError {
      case _ => IllegalArgumentException(s"Failed to write image to $path")
    }
  }
}
