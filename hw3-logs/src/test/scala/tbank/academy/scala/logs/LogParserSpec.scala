package tbank.academy.scala.logs

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import java.time.OffsetDateTime
import java.time.format.DateTimeFormatter
import java.util.Locale

class LogParserSpec extends AnyFlatSpec with Matchers {

  "LogParser" should "parse a correct NGINX log line" in {
    val line =
      """93.180.71.3 - - [17/May/2015:08:05:32 +0000] "GET /downloads/product_1 HTTP/1.1" 304 0 "-" "Debian APT-HTTP/1.3""""

    val result = LogParserImpl.parseLine(line)

    result should be(Symbol("isRight"))
    val entry = result.getOrElse(fail("Should be Right, but got Left"))

    entry.ip shouldBe "93.180.71.3"
    entry.timestamp shouldBe OffsetDateTime.parse(
      "17/May/2015:08:05:32 +0000",
      DateTimeFormatter.ofPattern("dd/MMM/yyyy:HH:mm:ss Z", Locale.ENGLISH)
    )
    entry.method shouldBe "GET"
    entry.url shouldBe "/downloads/product_1"
    entry.statusCode shouldBe 304
    entry.bytesSent shouldBe 0L
  }

  it should "return Left for invalid log format" in {
    val line   = "Not a log line at all"
    val result = LogParserImpl.parseLine(line)
    result should be(Symbol("isLeft"))
  }

  it should "handle missing protocol gracefully" in {
    val line   = """127.0.0.1 - - [17/May/2015:08:05:32 +0000] "GET /index.html" 200 1024 "-" "-""""
    val result = LogParserImpl.parseLine(line)
    result should be(Symbol("isRight"))
    result.map(_.protocol) shouldBe Right("")
  }
}
