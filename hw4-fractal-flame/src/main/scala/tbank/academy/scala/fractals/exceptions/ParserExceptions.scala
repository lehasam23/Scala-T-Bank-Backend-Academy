package tbank.academy.scala.fractals.exceptions

sealed class ParserExceptions(msg: String) extends RuntimeException(msg)

final case class InvalidArgumentException(arg: String, reason: String)
  extends ParserExceptions(s"Invalid argument '$arg': $reason")

final case class ArgumentParsingException(arg: String, reason: String)
  extends ParserExceptions(s"Error parsing argument '$arg': $reason")

final case class HelpOrUsageException(message: String) extends ParserExceptions(message)
