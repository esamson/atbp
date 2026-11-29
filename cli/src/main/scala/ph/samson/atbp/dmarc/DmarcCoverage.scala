package ph.samson.atbp.dmarc

import java.time.Instant

private[dmarc] object DmarcCoverage {
  case class Receiver(
      domain: String,
      receiver: String,
      earliestBegin: Instant,
      latestEnd: Instant,
      reports: Int,
      summary: DmarcSummary
  )

  case class SourceIp(domain: String, ip: String, observations: BigInt)

  def receivers(counted: Vector[DmarcReport]): Vector[Receiver] =
    counted
      .groupBy(report => (report.policyDomainKey, report.receiver))
      .iterator
      .map { case ((domain, receiver), reports) =>
        Receiver(
          domain,
          receiver,
          reports.map(_.begin).min,
          reports.map(_.end).max,
          reports.size,
          DmarcSummary.fromCounted(reports)
        )
      }
      .toVector
      .sortBy(coverage =>
        (coverage.domain, -coverage.summary.observations, coverage.receiver)
      )

  def sourceIps(counted: Vector[DmarcReport]): Vector[SourceIp] =
    counted.iterator
      .flatMap(report =>
        report.rows.iterator.map(row =>
          (report.policyDomainKey, row.sourceIpKey) -> BigInt(row.count)
        )
      )
      .toVector
      .groupMapReduce(_._1)(_._2)(_ + _)
      .iterator
      .map { case ((domain, ip), observations) =>
        SourceIp(domain, ip, observations)
      }
      .toVector
      .sortBy(source => (source.domain, -source.observations, source.ip))

  def dispositions(report: DmarcReport): Vector[(String, BigInt)] =
    report.rows
      .groupMapReduce(_.disposition.getOrElse("unreported"))(row =>
        BigInt(row.count)
      )(_ + _)
      .toVector
      .sortBy(_._1)
}
