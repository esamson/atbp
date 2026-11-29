package ph.samson.atbp.dmarc

import java.net.Inet4Address
import java.net.Inet6Address
import java.time.Instant
import java.util.Locale
import scala.util.Try

case class ReportSource(fileName: String, memberName: Option[String]) {
  def displayName: String =
    memberName.fold(fileName)(name => s"$fileName!/$name")
}

object ReportSource {
  def apply(fileName: String): ReportSource = ReportSource(fileName, None)
}

case class DmarcField(name: String, value: String, language: Option[String])

object DmarcField {
  given Ordering[DmarcField] =
    Ordering.by(field => (field.name, field.value, field.language))
}

case class DmarcReport(
    source: ReportSource,
    receiver: String,
    policyDomain: String,
    reportId: String,
    begin: Instant,
    end: Instant,
    publishedPolicy: Vector[DmarcField],
    rows: Vector[DmarcRow]
) {
  private[dmarc] val policyDomainKey: String =
    policyDomain.toLowerCase(Locale.ROOT)
}

case class DmarcRow(
    sourceIp: String,
    count: Long,
    alignedDkim: Boolean,
    alignedSpf: Boolean,
    disposition: Option[String],
    identifiers: Vector[DmarcField],
    overrideReasons: Vector[Vector[DmarcField]],
    rawDkim: Vector[Vector[DmarcField]],
    rawSpf: Vector[Vector[DmarcField]]
) {
  private[dmarc] lazy val sourceIpKey: String =
    if (sourceIp.contains(':') && !sourceIp.contains('%')) {
      Try(Inet6Address.ofLiteral(sourceIp)).fold(
        _ => sourceIp,
        {
          // The JDK represents IPv4-mapped IPv6 literals as IPv4 addresses.
          case mapped: Inet4Address => s"::ffff:${mapped.getHostAddress}"
          case address              => address.getHostAddress
        }
      )
    } else sourceIp

  private[dmarc] def comparisonKey: DmarcRow =
    if (sourceIp == sourceIpKey) this else copy(sourceIp = sourceIpKey)

  def alignment: Alignment = (alignedDkim, alignedSpf) match {
    case (true, true)   => Alignment.Both
    case (false, true)  => Alignment.SpfOnly
    case (true, false)  => Alignment.DkimOnly
    case (false, false) => Alignment.Neither
  }
}

enum Alignment {
  case Both, SpfOnly, DkimOnly, Neither
}

case class DmarcSummary(
    both: BigInt,
    spfOnly: BigInt,
    dkimOnly: BigInt,
    neither: BigInt
) {
  def passes: BigInt = both + spfOnly + dkimOnly
  def observations: BigInt = passes + neither
}

object DmarcSummary {
  def from(reports: Seq[DmarcReport]): DmarcSummary =
    fromCounted(DmarcSelection.from(reports).counted.map(_.report))

  private[dmarc] def fromCounted(reports: Seq[DmarcReport]): DmarcSummary = {
    val counts = reports.iterator
      .flatMap(_.rows)
      .toVector
      .groupMapReduce(_.alignment)(row => BigInt(row.count))(_ + _)
      .withDefaultValue(BigInt(0))

    DmarcSummary(
      counts(Alignment.Both),
      counts(Alignment.SpfOnly),
      counts(Alignment.DkimOnly),
      counts(Alignment.Neither)
    )
  }
}
