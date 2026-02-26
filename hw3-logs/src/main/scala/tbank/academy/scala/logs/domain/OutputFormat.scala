package tbank.academy.scala.logs.domain

sealed trait OutputFormat

case object OutputFormat {
  case object Markdown extends OutputFormat
  case object Json     extends OutputFormat
  case object Adoc     extends OutputFormat

  def fromString(format: String): Either[String, OutputFormat] = format.toLowerCase match {
    case "markdown" | "md" => Right(Markdown)
    case "json"            => Right(Json)
    case "adoc"            => Right(Adoc)
    case unknown           => Left(s"Unsupported format: $unknown. Use: markdown, json, adoc")
  }
}
