package tbank.academy.scala.logs

import tbank.academy.scala.logs.domain.{Config, OutputFormat}
import cats.syntax.all._

import java.time.LocalDate
import java.time.format.DateTimeParseException
import scala.annotation.tailrec
import scala.util.Try

object ArgParser {

  private def splitParams(arg: List[String]): Either[String, List[(String, List[String])]] = {
    @tailrec
    def helper(args: List[String], acc: List[(String, List[String])]): Either[String, List[(String, List[String])]] =
      args match {
        case Nil                                  => Right(acc.reverse)
        case flag :: tail if flag.startsWith("-") =>
          val (values, rest) = tail.span(v => !v.startsWith("-"))
          if (values.isEmpty) Left(s"Flag '$flag' requires at least one value")
          else helper(rest, (flag, values) :: acc)
        case value :: _ => Left(s"Value '$value' provided without a preceding flag")
      }
    helper(arg, Nil)
  }

  private def matchFlag(cfg: Config, flag: String, values: List[String]): Either[String, Config] = {
    (flag, values) match {
      case ("--path" | "-p", _) =>
        Right(cfg.copy(logPaths = cfg.logPaths ++ values))
      case ("--output" | "-o", List(out)) =>
        Right(cfg.copy(outputFile = Some(out)))
      case ("--format" | "-f", List(fmt)) if Set("markdown", "json", "adoc").contains(fmt) =>
        OutputFormat.fromString(fmt).map(format => cfg.copy(format = format))
      case ("--from", List(dateStr)) =>
        parseIsoDate(dateStr).map(date => cfg.copy(fromDate = Some(date)))
      case ("--to", List(dateStr)) =>
        parseIsoDate(dateStr).map(date => cfg.copy(fromDate = Some(date)))
      case _ => Left(s"Unknown argument or value format: ($flag, ${values.mkString(" ")})")
    }
  }

  def parser(args: List[String]): Either[String, Config] = {
    for {
      params <- splitParams(args)
      config <- params.foldLeft(Right(Config()): Either[String, Config]) { (accE, param) =>
        accE.flatMap(cfg => matchFlag(cfg, param._1, param._2))
      }
      validConfig <- validated(config)
    } yield validConfig
  }

  private def validatedDate(config: Config): Either[String, Config] = {
    (config.fromDate, config.toDate) match {
      case (Some(from), Some(to)) if from.isAfter(to) =>
        Left(s"'from' date $from is after 'to' date $to")
      case _ => Right(config)
    }
  }

  private def validatedLogic(config: Config): Either[String, Config] = {
    if (config.logPaths.isEmpty) Left("Argument --path is required")
    else if (config.outputFile.isEmpty) Left("Argument --output is required")
    else {
      val invalidFiles = config.logPaths.filterNot(isValidExtension)
      if (invalidFiles.nonEmpty) Left(s"Invalid file extension for: ${invalidFiles.mkString(", ")}")
      else Right(config)
    }
  }

  private def validated(config: Config): Either[String, Config] = {
    for {
      _           <- validatedLogic(config)
      validConfig <- validatedDate(config)
    } yield validConfig
  }

  private def isValidExtension(path: String): Boolean = {
    val isUrl  = path.startsWith("http")
    val isGlob = path.contains("*")
    if (isUrl || isGlob) true
    else path.endsWith(".txt") || path.endsWith(".log")
  }

  private def parseIsoDate(str: String): Either[String, LocalDate] = {
    Try(LocalDate.parse(str)).toEither.leftMap {
      case _: DateTimeParseException => s"Invalid ISO8601 date: '$str'"
      case e                         => s"Error parsing date '$str': ${e.getMessage}"
    }
  }
}
