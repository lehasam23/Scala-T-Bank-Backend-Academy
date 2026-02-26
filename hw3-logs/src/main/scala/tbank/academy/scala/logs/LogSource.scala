package tbank.academy.scala.logs

import cats.effect.{IO, Resource}
import cats.syntax.all._
import java.io.FileNotFoundException
import java.nio.file.{DirectoryStream, Files, Path, Paths}
import scala.io.{BufferedSource, Source}
import scala.jdk.CollectionConverters._

trait LogSource {
  def makeSources(paths: List[String]): Resource[IO, List[BufferedSource]]
  def resolvePath(pathStr: String): IO[List[String]]
}

object LogSourceImpl extends LogSource {

  override def makeSources(paths: List[String]): Resource[IO, List[BufferedSource]] = {
    paths.traverse(createSourceResource)
  }

  override def resolvePath(pathStr: String): IO[List[String]] = {
    pathStr match {
      case p if p.startsWith("http") =>
        IO.pure(List(pathStr))
      case p if p.contains("*") || p.contains("?") =>
        getFilesExpanded(pathStr)
      case _ =>
        checkLocalFile(pathStr)
    }
  }

  private def checkLocalFile(pathStr: String): IO[List[String]] =
    IO.defer {
      val path = Paths.get(pathStr)
      if (Files.exists(path) && Files.isRegularFile(path)) {
        IO.pure(List(path.toAbsolutePath.toString))
      } else {
        IO.raiseError(new FileNotFoundException(s"File not found: $pathStr"))
      }
    }

  private def getFilesExpanded(globPattern: String): IO[List[String]] = {
    for {
      parts <- IO {
        val path    = Paths.get(globPattern)
        val dir     = Option(path.getParent).getOrElse(Paths.get("."))
        val pattern = Option(path.getFileName).map(_.toString).getOrElse("*")
        (dir, pattern)
      }
      (dir, pattern) = parts
      exists <- IO.blocking(Files.exists(dir))
      _      <- IO.raiseWhen(!exists)(new FileNotFoundException(s"Directory not found: $dir"))
      files  <- dirStreamResource(dir, pattern).use { stream =>
        IO.blocking {
          stream.iterator().asScala
            .map(_.toAbsolutePath.toString)
            .toList
        }
      }
      _ <- IO.raiseWhen(files.isEmpty)(new FileNotFoundException(s"No files match pattern: $globPattern"))
    } yield files
  }

  private def dirStreamResource(dir: Path, pattern: String): Resource[IO, DirectoryStream[Path]] = {
    Resource.fromAutoCloseable(
      IO.blocking(Files.newDirectoryStream(dir, pattern))
    )
  }

  private def createSourceResource(path: String): Resource[IO, BufferedSource] = {
    Resource.make {
      IO.blocking {
        if (path.startsWith("http")) Source.fromURL(path)
        else Source.fromFile(path)
      }
    } { src =>
      IO.blocking(src.close())
    }
  }
}
