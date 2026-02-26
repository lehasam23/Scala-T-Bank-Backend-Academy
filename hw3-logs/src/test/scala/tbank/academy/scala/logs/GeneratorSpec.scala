package tbank.academy.scala.logs

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tbank.academy.scala.logs.domain.Config
import tbank.academy.scala.logs.logic.LogStatistics

import java.time.LocalDate
import io.circe.parser._
import tbank.academy.scala.logs.domain.OutputFormat.Json

class GeneratorSpec extends AnyFlatSpec with Matchers {

  "ReportGenerator" should "generate valid Markdown" in {
    val stats = LogStatistics(
      totalRequests = 100,
      statusCodeCounts = Map(200 -> 90, 404 -> 10),
      resource = Map("/index.html" -> 50)
    )
    val config = Config(logPaths = List("test.log"))

    val report = Generator.generate(stats, config)

    report should include("#### Общая информация")
    report should include("|  Количество запросов  | 100 |")
    report should include("| 200 | OK | 90 |")
    report should include("| /index.html | 50 |")
  }

  it should "generate valid JSON structure" in {
    val stats = LogStatistics(
      totalRequests = 100,
      statusCodeCounts = Map(200 -> 90),
      requestsByDate = Map(LocalDate.parse("2024-01-01") -> 100)
    )
    val config       = Config(logPaths = List("test.log"), format = Json)
    val reportString = Generator.generate(stats, config)
    val jsonDoc      = parse(reportString).getOrElse(fail("Result is not a valid JSON"))
    val cursor       = jsonDoc.hcursor
    cursor.downField("totalRequestsCount").as[Long] should be(Right(100))
    cursor.downField("responseCodes").downArray.downField("code").as[Int] should be(Right(200))
    cursor.downField("requestsPerDate").downArray.downField("date").as[String] should be(Right("2024-01-01"))
  }
}
