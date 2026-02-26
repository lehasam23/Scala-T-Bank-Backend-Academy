package tbank.academy.scala.fractals

import cats.effect.{ExitCode, IO, IOApp}
import org.typelevel.log4cats.slf4j.Slf4jLogger
import org.typelevel.log4cats.Logger
import tbank.academy.scala.fractals.exceptions.{HelpOrUsageException, InvalidArgumentException}
import tbank.academy.scala.fractals.parser.ArgParser
import tbank.academy.scala.fractals.image.{ImageProcessor, ImageSaver}
import tbank.academy.scala.fractals.render.Render

object Main extends IOApp {

  implicit def logger: Logger[IO]                    = Slf4jLogger.getLogger[IO]
  override def run(args: List[String]): IO[ExitCode] = {
    val program = for {
      _      <- Logger[IO].info("=== Starting Fractal Flame Generator ===")
      _      <- Logger[IO].info("Parsing configuration...")
      config <- ArgParser.load(args)
      _      <- Logger[IO].info(
        s"Config: ${config.width}x${config.height}, Iterations: ${config.iterationCount}, Threads: ${config.threadCount}"
      )
      _         <- Logger[IO].info(s"Affines: ${config.affineTransformations.size} (Generated or Loaded)")
      _         <- Logger[IO].info("Starting render...")
      startTime <- IO.realTime
      matrix    <- Render.render(config)
      endTime   <- IO.realTime
      _         <- Logger[IO].info(s"Render completed in ${(endTime - startTime).toMillis} ms")
      _         <- Logger[IO].info(s"Applying Log-Gamma correction (Gamma: ${config.gamma})...")
      image = ImageProcessor.process(matrix, config.gamma)
      _ <- Logger[IO].info(s"Saving image to ${config.outputPath}...")
      _ <- ImageSaver.save(image, config.outputPath)
      _ <- Logger[IO].info("Done!")
    } yield ExitCode.Success
    program.handleErrorWith {
      case e: HelpOrUsageException =>
        Logger[IO].info(e.getMessage) >>
          Logger[IO].info("Use --help to see available options.") >>
          IO.pure(ExitCode.Success)
      case e: InvalidArgumentException =>
        Logger[IO].warn(s"Configuration Error: ${e.getMessage}") >>
          IO.pure(ExitCode.Error)
      case e =>
        Logger[IO].error(e)("Error: An unexpected error occurred during execution.") >>
          IO.pure(ExitCode.Error)
    }
  }
}
