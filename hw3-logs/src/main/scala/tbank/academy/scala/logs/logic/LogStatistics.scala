package tbank.academy.scala.logs.logic

import java.time.{LocalDate, OffsetDateTime}

case class LogStatistics(
    totalRequests: Long = 0,
    responseSizes: List[Long] = List.empty,
    statusCodeCounts: Map[Int, Int] = Map.empty,
    resource: Map[String, Int] = Map.empty,
    methods: Map[String, Int] = Map.empty,
    protocols: Map[String, Int] = Map.empty,
    requestsByDate: Map[LocalDate, Int] = Map.empty,
    startDate: Option[OffsetDateTime] = None,
    endDate: Option[OffsetDateTime] = None
) {

  def avgResponseSize: Long =
    if (responseSizes.isEmpty) 0
    else responseSizes.sum / responseSizes.size

  def maxResponseSize: Long =
    responseSizes.maxOption match {
      case Some(value) => value
      case None        => 0
    }

  def percentile95ResponseSize: Long = {
    if (responseSizes.isEmpty) 0
    else {
      val sorted = responseSizes.sorted
      val index  = Math.ceil(0.95 * sorted.size).toInt - 1
      sorted(math.min(index, sorted.size - 1))
    }
  }
}
