package ph.samson.atbp.dmarc

private[dmarc] case class DmarcSelection(
    counted: Vector[DmarcSelection.Counted],
    disputed: Vector[DmarcSelection.Disputed]
)

private[dmarc] object DmarcSelection {
  case class Counted(report: DmarcReport, sources: Vector[ReportSource])

  case class Candidate(report: DmarcReport, rowCounts: Map[DmarcRow, Int]) {
    def observations: BigInt =
      rowCounts.iterator.map { case (row, occurrences) =>
        BigInt(row.count) * occurrences
      }.sum
  }

  case class Disputed(candidates: Vector[Candidate]) {
    def report: DmarcReport = candidates.head.report
  }

  def from(reports: Seq[DmarcReport]): DmarcSelection = {
    val byIdentity = reports.groupBy(report =>
      (report.receiver, report.policyDomain, report.reportId)
    )
    val decisions = byIdentity.toVector.sortBy(_._1).map { case (_, copies) =>
      val ordered = copies.toVector
        .sortBy(copy => (copy.source.fileName, copy.source.memberName))
      if (ordered.size == 1) Right(Counted(ordered.head, ordered.map(_.source)))
      else {
        val candidates = ordered.map { report =>
          val rowCounts = report.rows.groupMapReduce(identity)(_ => 1)(_ + _)
          Candidate(report, rowCounts)
        }
        val first = candidates.head
        val equivalent = candidates.tail.forall(candidate =>
          candidate.report.begin == first.report.begin &&
            candidate.report.end == first.report.end &&
            candidate.report.publishedPolicy == first.report.publishedPolicy &&
            candidate.rowCounts == first.rowCounts
        )

        if (equivalent) Right(Counted(first.report, ordered.map(_.source)))
        else Left(Disputed(candidates))
      }
    }
    DmarcSelection(
      decisions.collect { case Right(counted) => counted },
      decisions.collect { case Left(disputed) => disputed }
    )
  }
}
