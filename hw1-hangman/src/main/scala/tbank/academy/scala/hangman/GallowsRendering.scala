package tbank.academy.scala.hangman

import scala.collection.immutable.ArraySeq

trait GallowsRendering {
  def gallowsStages: Seq[Seq[String]]
}

class GallowsRenderingImpl extends GallowsRendering {
  val gallowsStages: Seq[Seq[String]] = ArraySeq(
    ArraySeq(
      "  +----+ ",
      "  |    | ",
      "       | ",
      "       | ",
      "       | ",
      "       | ",
      "========="
    ),
    ArraySeq(
      "  +----+ ",
      "  |    | ",
      "  O    | ",
      "       | ",
      "       | ",
      "       | ",
      "========="
    ),
    ArraySeq(
      "  +----+ ",
      "  |    | ",
      "  O    | ",
      "  |    | ",
      "       | ",
      "       | ",
      "========="
    ),
    ArraySeq(
      "  +----+ ",
      "  |    | ",
      "  O    | ",
      " /|    | ",
      "       | ",
      "       | ",
      "========="
    ),
    ArraySeq(
      "  +----+ ",
      "  |    | ",
      "  O    | ",
      " /|\\   | ",
      "       | ",
      "       | ",
      "========="
    ),
    ArraySeq(
      "  +----+ ",
      "  |    | ",
      "  O    | ",
      " /|\\   | ",
      " /     | ",
      "       | ",
      "========="
    ),
    ArraySeq(
      "  +----+ ",
      "  |    | ",
      "  O    | ",
      " /|\\   | ",
      " / \\   | ",
      "       | ",
      "========="
    )
  )
}
