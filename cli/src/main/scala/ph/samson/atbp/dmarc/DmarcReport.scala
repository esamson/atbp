package ph.samson.atbp.dmarc

import java.time.Instant

case class ReportSource(fileName: String, memberName: Option[String]) {
  def displayName: String =
    memberName.fold(fileName)(name => s"$fileName!/$name")
}

object ReportSource {
  def apply(fileName: String): ReportSource = ReportSource(fileName, None)
}

case class DmarcReport(
    source: ReportSource,
    receiver: String,
    policyDomain: String,
    reportId: String,
    begin: Instant,
    end: Instant,
    rows: Vector[DmarcRow]
)

case class DmarcRow(
    sourceIp: String,
    count: Long,
    alignedDkim: Boolean,
    alignedSpf: Boolean
) {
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
  def from(reports: Seq[DmarcReport]): DmarcSummary = {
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
