package tbank.academy.scala.fractals.exceptions

sealed class WriteImageException(msg: String)          extends RuntimeException(msg)
final case class FailWriteImage(msg: String)           extends WriteImageException(msg)
final case class IllegalArgumentException(msg: String) extends WriteImageException(msg)
