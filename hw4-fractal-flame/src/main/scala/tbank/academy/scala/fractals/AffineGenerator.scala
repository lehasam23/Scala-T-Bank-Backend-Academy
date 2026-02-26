package tbank.academy.scala.fractals

import tbank.academy.scala.fractals.domain.{AffineTransformation, RGB}
import scala.util.Random

object AffineGenerator {

  def generate(count: Int, seed: Long): List[AffineTransformation] = {
    val random = new Random(seed)

    List.fill(count) {
      AffineTransformation(
        a = random.nextDouble() * 2 - 1,
        b = random.nextDouble() * 2 - 1,
        c = random.nextDouble() * 2 - 1,
        d = random.nextDouble() * 2 - 1,
        e = random.nextDouble() * 2 - 1,
        f = random.nextDouble() * 2 - 1,
        color = RGB(
          r = random.nextDouble(),
          g = random.nextDouble(),
          b = random.nextDouble()
        )
      )
    }
  }
}
