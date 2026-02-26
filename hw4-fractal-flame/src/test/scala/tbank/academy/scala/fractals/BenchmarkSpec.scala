package tbank.academy.scala.fractals

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger
import tbank.academy.scala.fractals.domain.{AffineTransformation, RGB}
import tbank.academy.scala.fractals.parser.{AppConfig, TransformationConfig}
import tbank.academy.scala.fractals.render.Render

class BenchmarkSpec extends AnyFlatSpec with Matchers {

  implicit def logger: Logger[IO] = Slf4jLogger.getLogger[IO]

  val baseConfig: AppConfig = AppConfig(
    width = 1000,
    height = 1000,
    seed = 42L,
    iterationCount = 5000000,
    outputPath = "test_bench.png",
    threadCount = 1,
    affineTransformations = List.fill(5)(
      AffineTransformation(0.5, 0.1, 0.0, 0.1, 0.5, 0.0, RGB(0.5, 0.5, 0.5))
    ),
    variations = List(TransformationConfig("swirl", 1.0)),
    gamma = 2.2,
    symmetryLevel = 1
  )

  def measureTime(config: AppConfig): Long = {
    val program = for {
      start <- IO.realTime
      _     <- Render.render(config)
      end   <- IO.realTime
    } yield (end - start).toMillis
    program.unsafeRunSync()
  }

  "Render" should "be faster in multi-threaded mode than single-threaded" in {
    val singleThreadTime = measureTime(baseConfig.copy(threadCount = 1))
    val multiThreadTime  = measureTime(baseConfig.copy(threadCount = 4))
    println(s"Single-threaded time: $singleThreadTime ms")
    println(s"Multi-threaded time: $multiThreadTime ms")
    println(f"Speedup: ${singleThreadTime.toDouble / multiThreadTime}%.2fx")
    multiThreadTime should be < singleThreadTime
  }
}
