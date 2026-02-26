package tbank.academy.scala.logs

import tbank.academy.scala.logs.domain.LogEntry

import java.time.format.DateTimeFormatter
import java.time.OffsetDateTime
import cats.syntax.all._

import java.util.Locale
import scala.util.Try
import scala.util.matching.Regex

trait LogParser {
  def parseLine(list: String): Either[String, LogEntry]
}

object LogParserImpl extends LogParser {

  private val logLinePattern: Regex = """^(\S+) - (\S+) \[(.+?)] "(.*?)" (\d{3}) (\d+|-) "([^"]*)" "([^"]*)"$""".r

  private val dateTimePattern = "dd/MMM/yyyy:HH:mm:ss Z"

  override def parseLine(line: String): Either[String, LogEntry] = {
    line match {
      case logLinePattern(ip, user, timestampStr, requestsStr, statusStr, bytesStr, referer, ua) =>
        for {
          timestamp  <- parseDate(timestampStr)
          statusCode <- statusStr.toIntOption.toRight(s"Invalid status code: $statusStr")
          bytesSent  <- bytesStr.toLongOption.toRight(s"Invalid bytes sent: $bytesStr")
          (method, url, protocol) = {
            val parts = requestsStr.split(" ")
            parts.length match {
              case 3 => (parts(0), parts(1), parts(2))
              case 2 => (parts(0), parts(1), "")
              case _ => ("", "", "")
            }
          }
        } yield LogEntry(
          ip = ip,
          user = user,
          timestamp = timestamp,
          request = s"$method $url $protocol",
          method = method,
          url = url,
          protocol = protocol,
          statusCode = statusCode,
          bytesSent = bytesSent,
          referer = referer,
          userAgent = ua
        )

      case _ => Left(s"Log line does not match expected format: $line")
    }
  }

  private def parseDate(timestampStr: String): Either[String, OffsetDateTime] = {
    val formatter = DateTimeFormatter.ofPattern(dateTimePattern, Locale.ENGLISH)
    Try(OffsetDateTime.parse(timestampStr, formatter)).toEither.leftMap(_ => s"Invalid timestamp: $timestampStr")
  }
}
