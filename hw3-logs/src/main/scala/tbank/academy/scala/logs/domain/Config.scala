package tbank.academy.scala.logs.domain

import java.time.LocalDate

case class Config(
    logPaths: List[String] = Nil,
    outputFile: Option[String] = None,
    format: OutputFormat = OutputFormat.Markdown,
    fromDate: Option[LocalDate] = None,
    toDate: Option[LocalDate] = None
)
