package tbank.academy.scala.logs.domain

import java.time.OffsetDateTime

case class LogEntry(
    ip: String,
    user: String,
    timestamp: OffsetDateTime,
    request: String,
    method: String,
    url: String,
    protocol: String,
    statusCode: Int,
    bytesSent: Long,
    referer: String,
    userAgent: String
)
