package tbank.academy.scala.logs
import io.circe.syntax._
import io.circe.generic.auto._
import tbank.academy.scala.logs.domain.{Config, OutputFormat}
import tbank.academy.scala.logs.logic.LogStatistics

import java.time.format.TextStyle
import java.util.Locale

object Generator {

  def generate(stats: LogStatistics, config: Config): String = {
    config.format match {
      case OutputFormat.Markdown => toMarkdown(stats, config)
      case OutputFormat.Json     => toJson(stats, config)
      case OutputFormat.Adoc     => toAdoc(stats, config)
    }
  }

  private def toAdoc(stats: LogStatistics, config: Config): String = {
    val fromDateStr = config.fromDate.map(_.toString).getOrElse("-")
    val toDateStr   = config.toDate.map(_.toString).getOrElse("-")
    val top10       = stats.resource.toList.sortBy(-_._2).take(10)
      .map { case (res, count) => s"| $res | $count" }
      .mkString("\n")
    val codes = stats.statusCodeCounts.toList.sortBy(_._1)
      .map { case (code, count) => s"| $code | ${codeName(code)} | $count" }
      .mkString("\n")

    s"""==== Общая информация
       |[options="header"]
       ||===
       || Метрика | Значение
       || Файл(-ы) | ${config.logPaths.mkString(", ")}
       || Начальная дата | $fromDateStr
       || Конечная дата | $toDateStr
       || Количество запросов | ${stats.totalRequests}
       || Средний размер ответа | ${stats.avgResponseSize}b
       || 95p размера ответа | ${stats.percentile95ResponseSize}b
       ||===
       |
       |==== Запрашиваемые ресурсы
       |[options="header"]
       ||===
       || Ресурс | Количество
       |$top10
       ||===
       |
       |==== Коды ответа
       |[options="header"]
       ||===
       || Код | Имя | Количество
       |$codes
       ||===
       |""".stripMargin
  }

  private def toJson(stats: LogStatistics, config: Config): String = {
    val sizeStats = ResponseSizeStats(
      average = stats.avgResponseSize.toDouble,
      max = stats.maxResponseSize,
      p95 = stats.percentile95ResponseSize
    )
    val resources = stats.resource.toList.sortBy(-_._2).map { case (res, count) =>
      ResourceStat(resource = res, totalRequestsCount = count.toLong)
    }
    val responseCodes = stats.statusCodeCounts.toList.sortBy(_._1).map { case (code, count) =>
      ResponseCodeStat(code = code, codeName = codeName(code), totalResponsesCount = count.toLong)
    }
    val requestsPerDate = stats.requestsByDate.toList.sortBy(_._1).map { case (date, count) =>
      val weekday = date.getDayOfWeek.getDisplayName(TextStyle.FULL, Locale.ENGLISH)
      val percent = if (stats.totalRequests > 0) (count.toDouble / stats.totalRequests) * 100 else 0.0
      DateStat(
        date = date.toString,
        weekday = weekday,
        totalRequestsCount = count.toLong,
        totalRequestsPercentage = BigDecimal(percent).setScale(2, BigDecimal.RoundingMode.HALF_UP)
      )
    }
    val report = ReportJson(
      files = config.logPaths,
      totalRequestsCount = stats.totalRequests,
      responseSizeInBytes = sizeStats,
      resources = resources,
      responseCodes = responseCodes,
      requestsPerDate = requestsPerDate,
      uniqueProtocols = stats.protocols.keys.toList
    )
    report.asJson.spaces2
  }

  private def toMarkdown(stats: LogStatistics, config: Config): String = {
    val fromDateStr = config.fromDate.map(_.toString).getOrElse("N/A")
    val toDateStr   = config.toDate.map(_.toString).getOrElse("N/A")
    val top10       = stats.resource.toList.sortBy(-_._2).take(10)
      .map { case (res, count) => s"| $res | $count |" }
      .mkString("\n")
    val codes = stats.statusCodeCounts.toList.sortBy(-_._2).map { case (code, count) =>
      s"| $code | ${codeName(code)} | $count |"
    }
      .mkString("\n")
    s"""#### Общая информация
       ||        Метрика        |     Значение |
       ||:---------------------:|-------------:|
       ||       Файл(-ы)        | ${config.logPaths.mkString(", ")} |
       ||    Начальная дата     | $fromDateStr |
       ||     Конечная дата     | $toDateStr |
       ||  Количество запросов  | ${stats.totalRequests} |
       || Средний размер ответа | ${stats.avgResponseSize}b |
       ||  95p размера ответа   | ${stats.percentile95ResponseSize}b |
       |
       |#### Запрашиваемые ресурсы
       ||     Ресурс      | Количество |
       ||:---------------:|-----------:|
       |$top10
       |
       |#### Коды ответа
       || Код |          Имя          | Количество |
       ||:---:|:---------------------:|-----------:|
       |$codes
       |""".stripMargin
  }

  private def codeName(code: Int): String = {
    code match {
      case 200 => "OK"
      case 201 => "Created"
      case 202 => "Accepted"
      case 204 => "No Content"
      case 301 => "Moved Permanently"
      case 302 => "Found"
      case 304 => "Not Modified"
      case 400 => "Bad Request"
      case 401 => "Unauthorized"
      case 403 => "Forbidden"
      case 404 => "Not Found"
      case 500 => "Internal Server Error"
      case 501 => "Not Implemented"
      case 502 => "Bad Gateway"
      case 503 => "Service Unavailable"
      case _   => "Unknown Status"
    }
  }
}
