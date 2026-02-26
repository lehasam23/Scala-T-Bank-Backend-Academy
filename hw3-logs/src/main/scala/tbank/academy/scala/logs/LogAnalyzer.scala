package tbank.academy.scala.logs

import cats.effect.{ExitCode, IO, IOApp}
import cats.syntax.all._
import tbank.academy.scala.logs.logic.StatCalc
import org.apache.logging.log4j.{LogManager, Logger}
import java.io.{FileNotFoundException, IOException}
import java.nio.charset.StandardCharsets
import java.nio.file.{FileAlreadyExistsException, Files, Path, Paths}

object LogAnalyzer extends IOApp {

  private val logger: Logger = LogManager.getLogger(getClass)

  override def run(args: List[String]): IO[ExitCode] = {
    (for {
      _          <- IO(logger.info("Application started"))
      config     <- IO.fromEither(ArgParser.parser(args).left.map(new IllegalArgumentException(_)))
      _          <- checkOutputPath(config.outputFile)
      paths      <- config.logPaths.traverse(path => LogSourceImpl.resolvePath(path)).map(_.flatten)
      outPathStr <- IO.fromOption(config.outputFile)(new IllegalArgumentException("Output file path is not specified"))
      _          <- IO(logger.info(s"Found ${paths.size} files to process"))
      _          <- LogSourceImpl.makeSources(paths).use { sources =>
        IO {
          val allLines = sources.iterator.flatMap(_.getLines())
          val entries  = allLines.flatMap { line =>
            LogParserImpl.parseLine(line) match {
              case Right(entry) => Some(entry)
              case Left(err)    =>
                logger.warn(s"Skip invalid line: $err")
                None
            }
          }
          val stats      = StatCalc.calculate(entries, config)
          val report     = Generator.generate(stats, config)
          val outputPath = Paths.get(outPathStr)
          Files.write(outputPath, report.getBytes(StandardCharsets.UTF_8))
          logger.info(s"Report successfully written to ${outputPath.toAbsolutePath}")
        }
      }
    } yield ExitCode.Success).handleErrorWith {
      case e: IllegalArgumentException   => IO(logger.error(s"Invalid arguments ${e.getMessage}")).as(ExitCode(2))
      case e: FileNotFoundException      => IO(logger.error(s"File not found: ${e.getMessage}")).as(ExitCode(2))
      case e: FileAlreadyExistsException => IO(logger.error(s"File error: ${e.getMessage}")).as(ExitCode(2))
      case e: IOException                => IO(logger.error(s"I/O Error: ${e.getMessage}")).as(ExitCode(2))
      case e: Throwable                  => IO(logger.fatal(s"Unexpected error: ${e.getMessage}", e)).as(ExitCode(1))
    }
  }

  private def checkOutputPath(outputFile: Option[String]): IO[Unit] = {
    outputFile.traverse_ { outPath =>
      for {
        path   <- IO(Paths.get(outPath))
        exists <- IO(Files.exists(path))
        _      <- IO.raiseWhen(exists)(new FileAlreadyExistsException(s"Output file $outPath already exists"))
        _      <- Option(path.toAbsolutePath.getParent).traverse_(pathExists)
      } yield ()
    }
  }

  private def pathExists(path: Path): IO[Unit] = {
    for {
      exists <- IO.blocking(Files.exists(path))
      _      <- IO.raiseWhen(!exists)(new FileNotFoundException(s"Output directory $path does not exist"))
    } yield ()
  }
}
