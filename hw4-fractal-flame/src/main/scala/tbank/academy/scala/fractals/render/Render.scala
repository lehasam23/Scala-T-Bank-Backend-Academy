package tbank.academy.scala.fractals.render

import cats.effect.IO
import cats.syntax.all._
import org.typelevel.log4cats.Logger
import tbank.academy.scala.fractals.parser.AppConfig
import tbank.academy.scala.fractals.domain.{AffineTransformation, Point, RGB, Rect, Variation}

import scala.annotation.tailrec
import scala.util.Random
import scala.math.{Pi, cos, sin}

object Render {

  private val FuseSteps = 20

  def render(config: AppConfig)(implicit logger: Logger[IO]): IO[PixelMatrix] = {
    val weightedVariationsIO: IO[Vector[(Double, Variation)]] = {
      val totalWeight = config.variations.map(_.weight).sum
      config.variations.foldLeft(IO.pure((0.0, Vector.empty[(Double, Variation)]))) { (accIO, conf) =>
        accIO.flatMap { case (currentThreshold, accVector) =>
          Variation.fromString(conf.name) match {
            case Some(v) =>
              val normalizedWeight = conf.weight / totalWeight
              val nextThreshold    = currentThreshold + normalizedWeight
              IO.pure((nextThreshold, accVector :+ (nextThreshold -> v)))
            case None =>
              IO.raiseError(new IllegalArgumentException(s"Unknown variation: ${conf.name}"))
          }
        }
      }.map(_._2)
    }

    weightedVariationsIO.flatMap { variationsCdf =>
      val threads        = Math.max(1, config.threadCount)
      val totalSteps     = config.iterationCount.toLong
      val stepsPerThread = totalSteps / threads
      val aspectRatio    = config.width.toDouble / config.height.toDouble
      val worldBounds    = Rect(x = -aspectRatio, y = -1.0, width = aspectRatio * 2, height = 2.0)
      Logger[IO].info(s"Render start: $totalSteps iterations on $threads threads...") >>
        (0 until threads).toList.parTraverse { i =>
          val threadSeed = config.seed + i
          IO.blocking {
            val chunk = renderChunk(
              steps = stepsPerThread,
              seed = threadSeed,
              width = config.width,
              height = config.height,
              worldBounds = worldBounds,
              affines = config.affineTransformations,
              variationsCdf = variationsCdf,
              symmetry = config.symmetryLevel
            )
            chunk
          } flatMap { chunk =>
            Logger[IO].info(s"Thread $i/${threads - 1} completed (${(100.0 / threads).toInt}% of work)") >>
              IO.pure(chunk)
          }
        }.map { _.reduceOption(_ merge _).getOrElse(PixelMatrix.create(config.width, config.height)) }
    }
  }

  private def renderChunk(
      steps: Long,
      seed: Long,
      width: Int,
      height: Int,
      worldBounds: Rect,
      affines: List[AffineTransformation],
      variationsCdf: Vector[(Double, Variation)],
      symmetry: Int
  ): PixelMatrix = {
    val random        = new Random(seed)
    val initialMatrix = PixelMatrix.create(width, height)
    val startPoint    = Point(random.nextDouble() * 2 - 1, random.nextDouble() * 2 - 1)
    val startColor    = RGB(random.nextDouble(), random.nextDouble(), random.nextDouble())
    chaosGame(
      stepsRemaining = steps + FuseSteps,
      currentStep = -FuseSteps,
      currentPoint = startPoint,
      currentColor = startColor,
      matrix = initialMatrix,
      affines = affines,
      variationsCdf = variationsCdf,
      random = random,
      width = width,
      height = height,
      worldBounds = worldBounds,
      symmetry = Math.max(1, symmetry)
    )
  }

  @tailrec
  private def chaosGame(
      stepsRemaining: Long,
      currentStep: Int,
      currentPoint: Point,
      currentColor: RGB,
      matrix: PixelMatrix,
      affines: List[AffineTransformation],
      variationsCdf: Vector[(Double, Variation)],
      random: Random,
      width: Int,
      height: Int,
      worldBounds: Rect,
      symmetry: Int
  ): PixelMatrix = {
    if (stepsRemaining <= 0) {
      matrix
    } else {
      val affine     = affines(random.nextInt(affines.size))
      val r          = random.nextDouble()
      val variation  = variationsCdf.find(_._1 >= r).map(_._2).getOrElse(variationsCdf.last._2)
      val pAffine    = affine(currentPoint)
      val pFinal     = variation(pAffine)
      val newColor   = currentColor.blend(affine.color)
      val nextMatrix = if (currentStep >= 0) {
        applySymmetryAndPlot(pFinal, newColor, matrix, symmetry, width, height, worldBounds)
      } else {
        matrix
      }
      chaosGame(
        stepsRemaining = stepsRemaining - 1,
        currentStep = currentStep + 1,
        currentPoint = pFinal,
        currentColor = newColor,
        matrix = nextMatrix,
        affines = affines,
        variationsCdf = variationsCdf,
        random = random,
        width = width,
        height = height,
        worldBounds = worldBounds,
        symmetry = symmetry
      )
    }
  }

  private def applySymmetryAndPlot(
      p: Point,
      color: RGB,
      matrix: PixelMatrix,
      symmetry: Int,
      width: Int,
      height: Int,
      bounds: Rect
  ): PixelMatrix = {
    (0 until symmetry).foldLeft(matrix) { (currentMatrix, i) =>
      val theta        = 2 * Pi * i / symmetry
      val rotatedX     = p.x * cos(theta) - p.y * sin(theta)
      val rotatedY     = p.x * sin(theta) + p.y * cos(theta)
      val rotatedPoint = Point(rotatedX, rotatedY)
      if (bounds.contains(rotatedPoint)) {
        val normalizedX = (rotatedPoint.x - bounds.x) / bounds.width
        val normalizedY = (rotatedPoint.y - bounds.y) / bounds.height
        val pixelX      = (normalizedX * width).toInt
        val pixelY      = (normalizedY * height).toInt
        currentMatrix.hit(pixelX, pixelY, color)
      } else {
        currentMatrix
      }
    }
  }
}
