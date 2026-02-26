package tbank.academy.scala.logs

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tbank.academy.scala.logs.domain.OutputFormat.Markdown

class ArgParserSpec extends AnyFlatSpec with Matchers {

  "ArgParser" should "parse valid arguments" in {
    val args   = List("--path", "access.log", "--output", "report.md", "--format", "markdown")
    val result = ArgParser.parser(args)
    result should be(Symbol("isRight"))
    val config = result.getOrElse(fail())
    config.logPaths should contain("access.log")
    config.outputFile shouldBe Some("report.md")
    config.format shouldBe Markdown
  }

  it should "handle multiple paths" in {
    val args   = List("--path", "a.log", "b.log", "--output", "out.json")
    val result = ArgParser.parser(args)
    result.map(_.logPaths) shouldBe Right(List("a.log", "b.log"))
  }

  it should "fail if required arguments are missing" in {
    val args   = List("--path", "access.log")
    val result = ArgParser.parser(args)

    result should be(Symbol("isLeft"))
    result.left.getOrElse("") should include("required")
  }

  it should "fail on invalid date format" in {
    val args   = List("--path", "a.log", "--output", "out.md", "--from", "invalid-date")
    val result = ArgParser.parser(args)

    result should be(Symbol("isLeft"))
    result.left.getOrElse("") should include("Invalid ISO8601 date")
  }
}
