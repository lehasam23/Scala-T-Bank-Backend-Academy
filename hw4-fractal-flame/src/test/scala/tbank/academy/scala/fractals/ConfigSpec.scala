package tbank.academy.scala.fractals

import cats.effect.unsafe.implicits.global
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tbank.academy.scala.fractals.parser.ArgParser

class ConfigSpec extends AnyFlatSpec with Matchers {

  "ArgParser" should "parse basic CLI arguments correctly" in {
    val args = List(
      "--width",
      "800",
      "--height",
      "600",
      "--seed",
      "12345",
      "--threads",
      "8"
    )

    val config = ArgParser.load(args).unsafeRunSync()
    config.width shouldBe 800
    config.height shouldBe 600
    config.seed shouldBe 12345L
    config.threadCount shouldBe 8
  }

  it should "parse functions string correctly" in {
    val args   = List("--functions", "swirl:0.5,horseshoe:1.5")
    val config = ArgParser.load(args).unsafeRunSync()
    config.variations should have size 2
    config.variations match {
      case head :: _ =>
        head.name shouldBe "swirl"
        head.weight shouldBe 0.5
      case Nil => fail("No variations parsed")
    }
  }

  it should "use default values when arguments are missing" in {
    val args   = List("--width", "1024")
    val config = ArgParser.load(args).unsafeRunSync()
    config.width shouldBe 1024
    config.height shouldBe 1080
    config.threadCount shouldBe 1
  }
}
