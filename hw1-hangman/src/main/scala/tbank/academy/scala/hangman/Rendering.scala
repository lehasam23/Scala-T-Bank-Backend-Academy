package tbank.academy.scala.hangman

trait Rendering {
  def draw(attempt: Int, gallowsRendering: GallowsRendering): Unit
}

class RenderingImpl extends Rendering {
  def draw(attempt: Int, gallowsRendering: GallowsRendering): Unit = {
    println(gallowsRendering.gallowsStages(gallowsRendering.gallowsStages.length - attempt - 1).mkString("\n"))
  }
}
