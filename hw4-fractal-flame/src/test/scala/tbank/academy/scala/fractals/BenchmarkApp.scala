package tbank.academy.scala.fractals

import cats.effect.{IO, IOApp}
import org.typelevel.log4cats.slf4j.Slf4jLogger
import org.typelevel.log4cats.Logger
import tbank.academy.scala.fractals.domain.{AffineTransformation, RGB}
import tbank.academy.scala.fractals.parser.{AppConfig, TransformationConfig}
import tbank.academy.scala.fractals.render.Render

object BenchmarkApp extends IOApp.Simple {

  implicit def logger: Logger[IO] = Slf4jLogger.getLogger[IO]
  val benchConfig: AppConfig      = AppConfig(
    width = 1920,
    height = 1080,
    seed = 777L,
    iterationCount = 10000000,
    outputPath = "bench_dummy.png",
    threadCount = 1,
    affineTransformations = List.fill(5)(
      AffineTransformation(0.5, 0.1, 0.0, 0.1, 0.5, 0.0, RGB(0.5, 0.5, 0.5))
    ),
    variations = List(TransformationConfig("swirl", 1.0)),
    gamma = 2.2,
    symmetryLevel = 1
  )

  def runTest(threads: Int): IO[Long] = {
    val config = benchConfig.copy(threadCount = threads)
    for {
      _     <- IO.println(s"Starting benchmark with $threads threads...")
      start <- IO.realTime
      _     <- Render.render(config)
      end   <- IO.realTime
    } yield (end - start).toMillis
  }

  override def run: IO[Unit] = {
    for {
      _  <- IO.println("=== FRACTAL FLAME BENCHMARK ===")
      _  <- IO.println(s"Iterations: ${benchConfig.iterationCount}, Size: ${benchConfig.width}x${benchConfig.height}")
      _  <- IO.println("Warming up (1 thread)...")
      _  <- runTest(1)
      t1 <- runTest(1)
      t2 <- runTest(2)
      t4 <- runTest(4)
      t8 <- runTest(8)
      _  <- IO.println("\n=== RESULTS ===")
      _  <- IO.println(s"1 Thread: $t1 ms")
      _  <- IO.println(f"2 Threads: $t2 ms (Speedup: ${t1.toDouble / t2}%.2f)")
      _  <- IO.println(f"4 Threads: $t4 ms (Speedup: ${t1.toDouble / t4}%.2f)")
      _  <- IO.println(f"8 Threads: $t8 ms (Speedup: ${t1.toDouble / t8}%.2f)")
    } yield ()
  }
}
