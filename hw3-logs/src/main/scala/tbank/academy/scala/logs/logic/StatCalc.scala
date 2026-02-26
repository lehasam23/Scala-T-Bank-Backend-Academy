package tbank.academy.scala.logs.logic

import tbank.academy.scala.logs.domain.{Config, LogEntry}

import java.time.{OffsetDateTime, ZoneOffset}
import scala.math.Ordered.orderingToOrdered

object StatCalc {

  def calculate(logs: Iterator[LogEntry], config: Config): LogStatistics = {

    val fromTime     = config.fromDate.map(_.atStartOfDay(ZoneOffset.UTC).toOffsetDateTime)
    val toTime       = config.toDate.map(_.atTime(23, 59, 59).atOffset(ZoneOffset.UTC))
    val filteredLogs = logs.filter { entry =>
      val validFrom = fromTime.forall(start => entry.timestamp >= start)
      val validTo   = toTime.forall(end => entry.timestamp <= end)
      validFrom && validTo
    }
    filteredLogs.foldLeft(LogStatistics()) { (stats, entry) =>
      updateStatistics(stats, entry)
    }
  }

  private def updateStatistics(stats: LogStatistics, entry: LogEntry): LogStatistics = {
    stats.copy(
      totalRequests = stats.totalRequests + 1,
      responseSizes = entry.bytesSent :: stats.responseSizes,
      statusCodeCounts = incrementMap(stats.statusCodeCounts, entry.statusCode),
      resource = incrementMap(stats.resource, entry.url),
      protocols = incrementMap(stats.protocols, entry.protocol),
      requestsByDate = incrementMap(stats.requestsByDate, entry.timestamp.toLocalDate),
      methods = incrementMap(stats.methods, entry.method),
      startDate = updateMinDate(stats.startDate, entry.timestamp),
      endDate = updateMaxDate(stats.endDate, entry.timestamp)
    )
  }

  private def incrementMap[K](map: Map[K, Int], key: K): Map[K, Int] = {
    val currentCount = map.getOrElse(key, 0)
    map + (key -> (currentCount + 1))
  }

  private def updateMinDate(currentMin: Option[OffsetDateTime], newDate: OffsetDateTime): Option[OffsetDateTime] = {
    currentMin match {
      case None                               => Some(newDate)
      case Some(min) if newDate.isBefore(min) => Some(newDate)
      case _                                  => currentMin
    }
  }

  private def updateMaxDate(currentMax: Option[OffsetDateTime], newDate: OffsetDateTime): Option[OffsetDateTime] = {
    currentMax match {
      case None                              => Some(newDate)
      case Some(max) if newDate.isAfter(max) => Some(newDate)
      case _                                 => currentMax
    }
  }
}
