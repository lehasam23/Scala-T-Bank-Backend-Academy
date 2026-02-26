package tbank.academy.scala.fractals.domain

import scala.math.{cos, sin, sqrt}

sealed trait Variation {
  def apply(p: Point): Point
}

object Variation {

  private case object Linear extends Variation {
    override def apply(p: Point): Point = p
  }

  private case object Sinusoidal extends Variation {
    override def apply(p: Point): Point =
      Point(sin(p.x), sin(p.y))
  }

  private case object Spherical extends Variation {
    override def apply(p: Point): Point = {
      val r2 = p.x * p.x + p.y * p.y
      r2 match {
        case 0 => Point(0, 0)
        case _ => Point(p.x / r2, p.y / r2)
      }
    }
  }

  private case object Swirl extends Variation {
    override def apply(p: Point): Point = {
      val r2    = p.x * p.x + p.y * p.y
      val sinR2 = sin(r2)
      val cosR2 = cos(r2)
      Point(
        p.x * sinR2 - p.y * cosR2,
        p.x * cosR2 + p.y * sinR2
      )
    }
  }

  private case object Horseshoe extends Variation {
    override def apply(p: Point): Point = {
      val r = sqrt(p.x * p.x + p.y * p.y)
      r match {
        case 0 => Point(0, 0)
        case _ => Point((p.x - p.y) * (p.x + p.y) / r, 2 * p.x * p.y / r)
      }
    }
  }

  def fromString(name: String): Option[Variation] = name.toLowerCase match {
    case "linear"     => Some(Linear)
    case "sinusoidal" => Some(Sinusoidal)
    case "spherical"  => Some(Spherical)
    case "swirl"      => Some(Swirl)
    case "horseshoe"  => Some(Horseshoe)
    case _            => None
  }
}
