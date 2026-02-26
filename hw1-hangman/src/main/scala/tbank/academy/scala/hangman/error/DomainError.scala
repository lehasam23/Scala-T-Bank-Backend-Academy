package tbank.academy.scala.hangman.error

sealed trait DomainError
case class InvalidCharacterError(message: String) extends DomainError
