package tbank.academy.scala.logs

case class ResponseSizeStats(
    average: Double,
    max: Long,
    p95: Long
)

case class ResourceStat(
    resource: String,
    totalRequestsCount: Long
)

case class ResponseCodeStat(
    code: Int,
    codeName: String,
    totalResponsesCount: Long
)

case class DateStat(
    date: String,
    weekday: String,
    totalRequestsCount: Long,
    totalRequestsPercentage: BigDecimal
)

case class ReportJson(
    files: List[String],
    totalRequestsCount: Long,
    responseSizeInBytes: ResponseSizeStats,
    resources: List[ResourceStat],
    responseCodes: List[ResponseCodeStat],
    requestsPerDate: List[DateStat],
    uniqueProtocols: List[String]
)
