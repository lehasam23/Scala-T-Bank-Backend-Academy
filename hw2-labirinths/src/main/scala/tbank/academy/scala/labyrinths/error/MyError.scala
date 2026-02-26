package tbank.academy.scala.labyrinths.error

sealed trait MyError extends RuntimeException {
  def msg: String
}
case class IllegalArgumentException(msg: String) extends MyError
case class WrongFormatException(msg: String)     extends MyError
case class MissingFlagException(msg: String)     extends MyError
case class ParsingException(msg: String)         extends MyError
