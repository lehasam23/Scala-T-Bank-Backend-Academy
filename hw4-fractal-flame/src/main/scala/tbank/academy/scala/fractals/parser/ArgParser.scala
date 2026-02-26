package tbank.academy.scala.fractals.parser

import cats.effect.{IO, Resource}
import cats.syntax.all._
import com.monovore.decline._
import io.circe.parser.decode
import tbank.academy.scala.fractals.domain.{AffineTransformation, RGB}
import tbank.academy.scala.fractals.AffineGenerator
import tbank.academy.scala.fractals.exceptions.{
  ArgumentParsingException,
  HelpOrUsageException,
  InvalidArgumentException,
  ParserExceptions
}

import scala.io.Source
import scala.util.Random

object ArgParser {

  private val DefaultWidth      = 1920
  private val DefaultHeight     = 1080
  private val DefaultSeed       = 5L
  private val DefaultIterations = 2500
  private val DefaultOutputPath = "result.png"
  private val DefaultThreads    = 1
  private val DefaultGamma      = 1.0
  private val DefaultSymmetry   = 1

  private def parseFunctions(input: String): Either[ParserExceptions, List[TransformationConfig]] = {
    input.split(',').toList.traverse { part =>
      part.split(':').toList match {
        case name :: weightStr :: Nil =>
          weightStr.toDoubleOption.toRight(ArgumentParsingException(part, s"Invalid weight: '$weightStr'")).map {
            weight =>
              TransformationConfig(name.trim, weight)
          }
        case _ =>
          Left(ArgumentParsingException(part, "Function must be in the format 'name:weight'"))
      }
    }
  }

  private def parseAffine(input: String): Either[ParserExceptions, List[AffineParamConfig]] = {
    input.split('/').toList.traverse { block =>
      val parts = block.split(',').map(_.trim).toList
      parts.traverse(s =>
        s.toDoubleOption.toRight(ArgumentParsingException(block, s"Invalid number: '$s'"))
      ).flatMap {
        case List(a, b, c, d, e, f) => Right(AffineParamConfig(a, b, c, d, e, f))
        case _ => Left(ArgumentParsingException(block, "Affine params must have 6 numbers separated by commas"))
      }
    }
  }

  private val widthOpt: Opts[Option[Int]]  = Opts.option[Int]("width", "Image width", short = "w").orNone
  private val heightOpt: Opts[Option[Int]] = Opts.option[Int]("height", "Image height", short = "h").orNone
  private val seedOpt: Opts[Option[Long]]  = Opts.option[Long]("seed", "Random seed").orNone
  private val iterOpt: Opts[Option[Int]]   =
    Opts.option[Int]("iteration-count", "Iterations per pixel", short = "i").orNone
  private val outOpt: Opts[Option[String]]  = Opts.option[String]("output-path", "Output PNG path", short = "o").orNone
  private val threadsOpt: Opts[Option[Int]] = Opts.option[Int]("threads", "Thread count", short = "t").orNone
  private val configOpt: Opts[Option[String]] = Opts.option[String]("config", "Path to JSON config").orNone
  private val gammaOpt: Opts[Option[Double]]  =
    Opts.option[Double]("gamma", "Gamma correction value", short = "g").orNone
  private val symmetryOpt: Opts[Option[Int]] = Opts.option[Int]("symmetry-level", "Symmetry level", short = "s").orNone
  private val funcOpt: Opts[Option[List[TransformationConfig]]] =
    Opts.option[String]("functions", "Functions list", short = "f").mapValidated(s =>
      parseFunctions(s).leftMap(_.getMessage).toValidatedNel
    ).orNone
  private val affineOpt: Opts[Option[List[AffineParamConfig]]] =
    Opts.option[String]("affine-params", "Affine params", short = "a").mapValidated(s =>
      parseAffine(s).leftMap(_.getMessage).toValidatedNel
    ).orNone

  private case class CliArgs(
      width: Option[Int],
      height: Option[Int],
      seed: Option[Long],
      iterations: Option[Int],
      output: Option[String],
      threads: Option[Int],
      configPath: Option[String],
      functions: Option[List[TransformationConfig]],
      affine: Option[List[AffineParamConfig]],
      gamma: Option[Double],
      symmetry: Option[Int]
  )

  private val command: Command[CliArgs] = Command("fractal-flame", "Generate fractal flame") {
    (
      widthOpt,
      heightOpt,
      seedOpt,
      iterOpt,
      outOpt,
      threadsOpt,
      configOpt,
      funcOpt,
      affineOpt,
      gammaOpt,
      symmetryOpt
    ).mapN(CliArgs.apply)
  }

  def load(args: List[String]): IO[AppConfig] = {
    for {
      cli        <- parseCliArgs(args)
      jsonConfig <- loadJsonConfig(cli.configPath)
      config     <- merge(cli, jsonConfig)
    } yield config
  }

  private def loadJsonConfig(pathOpt: Option[String]): IO[Option[FractalConfig]] = {
    pathOpt match {
      case Some(path) =>
        Resource.fromAutoCloseable(IO.blocking(Source.fromFile(path)))
          .use(source => IO.blocking(source.mkString))
          .flatMap(content => IO.fromEither(decode[FractalConfig](content)))
          .map(Some(_))
          .handleErrorWith { e =>
            IO.raiseError(InvalidArgumentException("Config error", e.getMessage))
          }
      case None =>
        IO.pure(None)
    }
  }

  private def parseCliArgs(args: List[String]): IO[CliArgs] = {
    IO.fromEither(
      command.parse(args).leftMap { help =>
        if (help.errors.isEmpty) HelpOrUsageException(help.toString)
        else InvalidArgumentException("command line", help.toString)
      }
    )
  }

  private def merge(cli: CliArgs, json: Option[FractalConfig]): IO[AppConfig] = {
    def pick[T](cliVal: Option[T], jsonVal: Option[T], default: T): T = cliVal.orElse(jsonVal).getOrElse(default)
    val finalWidth    = pick(cli.width, json.flatMap(_.size).map(_.width), DefaultWidth)
    val finalHeight   = pick(cli.height, json.flatMap(_.size).map(_.height), DefaultHeight)
    val finalSeed     = pick(cli.seed, json.flatMap(_.seed), DefaultSeed)
    val finalIter     = pick(cli.iterations, json.flatMap(_.iterationCount), DefaultIterations)
    val finalOut      = pick(cli.output, json.flatMap(_.outputPath), DefaultOutputPath)
    val finalThreads  = pick(cli.threads, json.flatMap(_.threads), DefaultThreads)
    val finalGamma    = pick(cli.gamma, json.flatMap(_.gamma), DefaultGamma)
    val finalSymmetry = pick(cli.symmetry, json.flatMap(_.symmetryLevel), DefaultSymmetry)
    val finalFuncs    = pick(cli.functions, json.flatMap(_.functions), List(TransformationConfig("swirl", 1.0)))
    val rawAffine     = pick(cli.affine, json.flatMap(_.affineParams), List.empty)
    val finalAffineIO = IO.delay {
      val rng = new Random(finalSeed)
      if (rawAffine.nonEmpty) {
        rawAffine.map { p =>
          val color = RGB(rng.nextDouble(), rng.nextDouble(), rng.nextDouble())
          AffineTransformation(p.a, p.b, p.c, p.d, p.e, p.f, color)
        }
      } else {
        val count = 2 + rng.nextInt(4)
        AffineGenerator.generate(count, finalSeed)
      }
    }

    finalAffineIO.map(finalAffine =>
      AppConfig(
        width = finalWidth,
        height = finalHeight,
        seed = finalSeed,
        iterationCount = finalIter,
        outputPath = finalOut,
        threadCount = finalThreads,
        affineTransformations = finalAffine,
        variations = finalFuncs,
        gamma = finalGamma,
        symmetryLevel = finalSymmetry
      )
    )
  }
}
