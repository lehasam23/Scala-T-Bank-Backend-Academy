package tbank.academy.scala.logs

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tbank.academy.scala.logs.domain.{Config, LogEntry}
import tbank.academy.scala.logs.logic.StatCalc

import java.time.OffsetDateTime

class StatCalcSpec extends AnyFlatSpec with Matchers {

  def mkEntry(bytes: Long, status: Int, date: String = "2024-01-01T12:00:00Z"): LogEntry = {
    LogEntry(
      ip = "127.0.0.1",
      user = "-",
      timestamp = OffsetDateTime.parse(date),
      request = "REQ",
      method = "GET",
      url = "/test",
      protocol = "HTTP/1.1",
      statusCode = status,
      bytesSent = bytes,
      referer = "-",
      userAgent = "-"
    )
  }

  "StatisticsCalculator" should "calculate basic metrics correctly" in {
    val logs = List(
      mkEntry(bytes = 100, status = 200),
      mkEntry(bytes = 200, status = 404),
      mkEntry(bytes = 300, status = 200)
    ).iterator

    val stats = StatCalc.calculate(logs, Config())

    stats.totalRequests shouldBe 3
    stats.avgResponseSize shouldBe 200
    stats.maxResponseSize shouldBe 300
    stats.statusCodeCounts(200) shouldBe 2
    stats.statusCodeCounts(404) shouldBe 1
  }

  it should "calculate 95th percentile correctly" in {
    val entries = (1 to 100).map(i => mkEntry(bytes = i.toLong, status = 200)).iterator
    val stats   = StatCalc.calculate(entries, Config())
    stats.percentile95ResponseSize shouldBe 95
  }

  it should "filter logs by date" in {
    val logs = List(
      mkEntry(100, 200, "2024-01-01T10:00:00Z"),
      mkEntry(100, 200, "2024-02-01T10:00:00Z"),
      mkEntry(100, 200, "2023-12-31T10:00:00Z")
    ).iterator
    val from   = java.time.LocalDate.parse("2024-01-01")
    val to     = java.time.LocalDate.parse("2024-01-31")
    val config = Config(fromDate = Some(from), toDate = Some(to))
    val stats  = StatCalc.calculate(logs, config)
    stats.totalRequests shouldBe 1
  }
}
