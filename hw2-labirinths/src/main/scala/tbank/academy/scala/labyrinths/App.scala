package tbank.academy.scala.labyrinths

import cats.effect.{ExitCode, IO, IOApp, Resource}
import tbank.academy.scala.labyrinths.dto.{CellType, Point}
import cats.implicits._
import tbank.academy.scala.labyrinths.error.{
  IllegalArgumentException,
  MissingFlagException,
  MyError,
  ParsingException,
  WrongFormatException
}

import java.io.{File, PrintWriter}
import scala.io.Source

object App extends IOApp {
  override def run(args: List[String]): IO[ExitCode] = {
    args match {
      case "generate" :: rest => handleGenerate(rest)
      case "solve" :: rest    => handleSolve(rest)
      case _                  => printHelp.as(ExitCode.Error)
    }
  }

  implicit class FlagsOps(val flags: Map[String, String]) {

    def required[T](key: String)(parser: String => Either[MyError, T]): IO[T] = {
      val result = for {
        str <- flags.get(key).toRight(MissingFlagException(s"Flag --$key not indicated"))
        res <- parser(str).left.map(origErr =>
          ParsingException(s"Wrong value for flag --$key. Details: ${origErr.msg}")
        )
      } yield res
      IO.fromEither(result)
    }

    def optional[T](key: String, default: T)(parser: String => Either[MyError, T]): IO[T] = {
      flags.get(key) match {
        case Some(value) => IO.fromEither(parser(value).left.map(origErr =>
            ParsingException(s"Wrong value for flag --$key. Details: ${origErr.msg}")
          ))
        case None => IO.pure(default)
      }
    }
  }

  private def handleGenerate(args: List[String]): IO[ExitCode] = {
    val flagEither = parseFlags(args)
    (for {
      flags <- IO.fromEither(flagEither.left.map(origErr =>
        ParsingException(s"Error parsing flags. Details:  ${origErr.msg}")
      ))
      generator    <- flags.required("algorithm")(parseGen)
      width        <- flags.required("width")(parseInt(_, "width"))
      height       <- flags.required("height")(parseInt(_, "height"))
      unicode      <- flags.optional("unicode", default = false)(parseUnicode)
      maze         <- IO(generator.generate(width, height))
      renderedMaze <- IO(MazeUtils.renderMaze(maze, None, unicode))
      _            <- outputResult(flags, renderedMaze)
    } yield ExitCode.Success).handleErrorWith(printError)
  }

  private def handleSolve(args: List[String]): IO[ExitCode] = {
    val flagEither = parseFlags(args)
    (for {
      flags <- IO.fromEither(flagEither.left.map(origErr =>
        ParsingException(s"Error parsing flags. Details:  ${origErr.msg}")
      ))
      solver <- flags.required("algorithm")(parseSolver)
      fileIn <- IO.fromEither(flags.get("file").toRight(
        MissingFlagException("Flag --file not indicated")
      ))
      start          <- flags.required("start")(parsePoint)
      end            <- flags.required("end")(parsePoint)
      unicode        <- flags.optional("unicode", default = false)(parseUnicode)
      lines          <- readFile(fileIn)
      baseMaze       <- IO(MazeUtils.parseMaze(lines))
      mazeAfterStart <- IO(MazeUtils.setCell(baseMaze, start, CellType.Start))
      maze           <- IO(MazeUtils.setCell(mazeAfterStart, end, CellType.End))
      solve          <- solver.solve[IO](maze, start, end)
      _              <- IO.println(s"Solved path: ${solve.map(_.points)}")
      renderedMaze   <- IO(MazeUtils.renderMaze(maze, solve, unicode))
      _              <- outputResult(flags, renderedMaze)
    } yield ExitCode.Success).handleErrorWith(printError)
  }

  private def outputResult(flags: Map[String, String], renderedMaze: String): IO[Unit] = {
    flags.get("out") match {
      case Some(path) => writeFile(path, renderedMaze)
      case None       => IO.println(renderedMaze)
    }
  }

  private def parseUnicode(s: String): Either[MyError, Boolean] = {
    s.toLowerCase match {
      case "true"  => Right(true)
      case "false" => Right(false)
      case _       => Left(WrongFormatException(s"Wrong value for unicode: $s. Expected true or false"))
    }
  }

  private def parseFlags(args: List[String]): Either[MyError, Map[String, String]] = {
    args.foldLeft(Right(Map.empty[String, String]): Either[MyError, Map[String, String]]) {
      case (acc, arg) => acc.flatMap(accMap =>
          if (arg.startsWith("--")) {
            arg.substring(2).split("=", 2).toList match {
              case key :: value :: Nil if key.nonEmpty && value.nonEmpty =>
                Right(accMap + (key -> value))
              case _ =>
                Left(WrongFormatException(s"Wrong format for flag: $arg. Expected --key=value"))
            }
          } else {
            Left(WrongFormatException("""Arguments must start with "--""""))
          }
        )
    }
  }

  private def parsePoint(s: String): Either[MyError, Point] = {
    s.split(",", 2).toList match {
      case xStr :: yStr :: Nil =>
        for {
          x <- parseInt(xStr, "X-coordinate")
          y <- parseInt(yStr, "Y-coordinate")
        } yield Point(x, y)
      case _ => Left(WrongFormatException(s"Wrong format for point: $s. Expected x,y"))
    }
  }

  private def parseSolver(solver: String): Either[MyError, Solver] = {
    solver.toLowerCase match {
      case "astar"    => Right(AStarSolver)
      case "dijkstra" => Right(DijkstraSolver)
      case _          => Left(IllegalArgumentException(s"Unknown solver $solver"))
    }
  }

  private def readFile(path: String): IO[List[String]] = {
    Resource.fromAutoCloseable(IO.blocking(Source.fromFile(path))).use { source =>
      IO.blocking(source.getLines().toList)
    }
  }

  private def writeFile(path: String, outFile: String): IO[Unit] =
    Resource.fromAutoCloseable(IO.blocking(new PrintWriter(new File(path)))).use { writer =>
      IO.blocking {
        writer.write(outFile)
      }
    }

  private def parseInt(s: String, name: String): Either[MyError, Int] = {
    s.toIntOption.toRight(WrongFormatException(s"Wrong value for $name: $s. Expected an integer"))
  }

  private def parseGen(gen: String): Either[MyError, Generator] = {
    gen.toLowerCase match {
      case "dfs"  => Right(DfsGenerator)
      case "prim" => Right(PrimaGenerator)
      case _      => Left(IllegalArgumentException(s"Unknown generator $gen"))
    }
  }

  private def printHelp: IO[Unit] =
    IO.println(
      """
        |Error command.
        |Using:
        |  generate --algorithm=<dfs|prim> --width=<width> --height=<height> [--out=<file>]
        |  solve --algorithm=<dijkstra|astar> --file=<file_in> --start=<x_start,y_start> --end=<x_end,y_end> [--out=<file_out>]
        |""".stripMargin
    )

  private def printError(e: Throwable): IO[ExitCode] = IO.println(s"Error: ${e.getMessage}").as(ExitCode.Error)
}
