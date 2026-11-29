package ph.samson.atbp.dmarc

import java.math.RoundingMode

object DmarcHtml {
  def render(reports: Seq[DmarcReport]): String = render(reports, Seq.empty)

  private[atbp] def render(
      reports: Seq[DmarcReport],
      skipped: Seq[DmarcInputs.SkippedInput]
  ): String = {
    val selection = DmarcSelection.from(reports)
    val counted = selection.counted.map(_.report)
    val summary = DmarcSummary.fromCounted(counted)
    val totals = Seq(
      "Reports" -> counted.size.toString,
      "Observations" -> summary.observations.toString,
      "DMARC passes" -> summary.passes.toString,
      "DMARC failures" -> summary.neither.toString,
      "DMARC pass rate" -> passRate(summary.passes, summary.observations),
      "Both aligned" -> summary.both.toString,
      "SPF only" -> summary.spfOnly.toString,
      "DKIM only" -> summary.dkimOnly.toString,
      "Neither aligned" -> summary.neither.toString
    ).map { case (label, count) =>
      s"""<tr><th scope="row">$label</th><td>$count</td></tr>"""
    }.mkString("\n")

    val windows = counted
      .map { report =>
        s"""<tr><td>${escape(report.receiver)}</td><td>${escape(
            report.policyDomain
          )}</td>
           |<td>${escape(report.reportId)}</td><td>${report.begin}</td>
           |<td>${report.end}</td><td>${escape(
            report.source.displayName
          )}</td></tr>""".stripMargin
      }
      .mkString("\n")

    s"""<!doctype html>
       |<html lang="en">
       |<head>
       |  <meta charset="utf-8">
       |  <meta name="viewport" content="width=device-width, initial-scale=1">
       |  <title>DMARC aggregate report</title>
       |  <style>
       |    body { font-family: system-ui, sans-serif; margin: 2rem; }
       |    table { border-collapse: collapse; margin-block: 2rem; }
       |    caption { font-weight: bold; text-align: left; margin-bottom: .5rem; }
       |    th, td { border: 1px solid; padding: .35rem .7rem; text-align: left; }
       |  </style>
       |</head>
       |<body>
       |  <h1>DMARC aggregate report</h1>
       |  ${renderSkipped(skipped)}
       |  <table>
       |    <caption>Summary</caption>
       |    <thead><tr><th scope="col">Measure</th><th scope="col">Value</th></tr></thead>
       |    <tbody>$totals</tbody>
       |  </table>
       |  <table>
       |    <caption>Reporting windows</caption>
       |    <thead><tr><th scope="col">Receiver</th><th scope="col">Policy domain</th>
       |    <th scope="col">Report ID</th><th scope="col">Begin (UTC)</th>
       |    <th scope="col">End (UTC)</th><th scope="col">Source</th></tr></thead>
       |    <tbody>$windows</tbody>
       |  </table>
       |  ${renderCoverage(counted)}
       |  ${renderAffectedGroups(counted)}
       |  ${renderDuplicates(selection.counted)}
       |  ${renderDisputes(selection.disputed)}
       |</body>
       |</html>
       |""".stripMargin
  }

  private def renderCoverage(counted: Vector[DmarcReport]): String =
    if (counted.isEmpty) ""
    else {
      val receivers = DmarcCoverage.receivers(counted).map { coverage =>
        val summary = coverage.summary
        Vector(
          escape(coverage.domain),
          escape(coverage.receiver),
          coverage.earliestBegin.toString,
          coverage.latestEnd.toString,
          coverage.reports.toString,
          summary.observations.toString,
          summary.passes.toString,
          passRate(summary.passes, summary.observations)
        )
      }
      val sources = DmarcCoverage
        .sourceIps(counted)
        .map(source =>
          Vector(
            escape(source.domain),
            escape(source.ip),
            source.observations.toString
          )
        )
      val policies = counted
        .sortBy(report =>
          (
            report.policyDomain,
            report.receiver,
            report.begin,
            report.end,
            report.reportId
          )
        )
        .map { report =>
          val dispositions = DmarcCoverage
            .dispositions(report)
            .map { case (disposition, observations) =>
              s"${escape(disposition)} = $observations"
            }
          Vector(
            escape(report.policyDomain),
            escape(report.receiver),
            report.begin.toString,
            report.end.toString,
            escape(report.reportId),
            renderFields(report.publishedPolicy),
            if (dispositions.isEmpty) "unreported"
            else dispositions.mkString(", ")
          )
        }
      Vector(
        renderTable(
          "Receiver coverage",
          Vector(
            "Policy domain",
            "Receiver",
            "Earliest begin (UTC)",
            "Latest end (UTC)",
            "Distinct reports",
            "Observations",
            "DMARC passes",
            "DMARC pass rate"
          ),
          receivers
        ),
        renderTable(
          "Source IP volumes",
          Vector("Policy domain", "Source IP", "Observations"),
          sources
        ),
        renderTable(
          "Published policies and observed dispositions",
          Vector(
            "Policy domain",
            "Receiver",
            "Begin (UTC)",
            "End (UTC)",
            "Report ID",
            "Published policy",
            "Observed disposition counts"
          ),
          policies
        )
      ).mkString("\n")
    }

  private def renderAffectedGroups(reports: Vector[DmarcReport]): String = {
    val groups = reports
      .flatMap { report =>
        report.rows.flatMap { row =>
          val outcome = row.alignment match {
            case Alignment.Neither  => Some((0, "Full failure"))
            case Alignment.SpfOnly  => Some((1, "SPF-only pass"))
            case Alignment.DkimOnly => Some((2, "DKIM-only pass"))
            case Alignment.Both     => None
          }
          outcome.map { case (priority, label) =>
            (priority, label, report, row)
          }
        }
      }
      .sortBy { case (priority, _, report, row) =>
        (
          priority,
          -row.count,
          report.policyDomain,
          report.receiver,
          report.begin,
          report.end,
          row.sourceIp,
          report.source.displayName,
          report.reportId
        )
      }

    if (groups.isEmpty) ""
    else {
      val rows = groups.map { case (_, label, report, row) =>
        Vector(
          label,
          escape(report.policyDomain),
          escape(report.receiver),
          report.begin.toString,
          report.end.toString,
          escape(row.sourceIp),
          row.count.toString,
          alignmentResult(row.alignedSpf),
          alignmentResult(row.alignedDkim),
          escape(report.source.displayName),
          renderAuthentication(row.rawSpf, Vector("domain", "result")),
          renderAuthentication(
            row.rawDkim,
            Vector("domain", "result", "selector")
          )
        )
      }
      renderTable(
        "Affected observation groups",
        Vector(
          "DMARC outcome",
          "Policy domain",
          "Receiver",
          "Begin (UTC)",
          "End (UTC)",
          "Source IP",
          "Observations",
          "SPF alignment",
          "DKIM alignment",
          "Source file/member",
          "Raw SPF",
          "Raw DKIM"
        ),
        rows
      )
    }
  }

  private def renderAuthentication(
      entries: Vector[Vector[DmarcField]],
      expectedFields: Vector[String]
  ): String =
    renderList(entries.map { fields =>
      val missing =
        expectedFields.filterNot(name => fields.exists(_.name == name))
      renderFields((fields ++ missing.map(DmarcField(_, "", None))).sorted)
    })

  private def renderTable(
      caption: String,
      columns: Vector[String],
      rows: Vector[Vector[String]]
  ): String = {
    val headings =
      columns.map(column => s"""<th scope="col">$column</th>""").mkString
    val body = rows
      .map(cells => cells.mkString("<tr><td>", "</td><td>", "</td></tr>"))
      .mkString("\n")
    s"""<table>
       |  <caption>$caption</caption>
       |  <thead><tr>$headings</tr></thead>
       |  <tbody>$body</tbody>
       |</table>""".stripMargin
  }

  private def renderDuplicates(
      reports: Vector[DmarcSelection.Counted]
  ): String = {
    val duplicates = reports.filter(_.sources.size > 1)
    if (duplicates.isEmpty) ""
    else {
      val rows = duplicates
        .map { counted =>
          val report = counted.report
          val showDomain =
            counted.sources.exists(_.policyDomain != report.policyDomain)
          val sources = counted.sources.map { evidence =>
            renderEvidenceSource(
              evidence.source,
              Option.when(showDomain)(evidence.policyDomain)
            )
          }
          s"""<tr><td>${escape(report.receiver)}</td><td>${escape(
              report.policyDomain
            )}</td>
             |<td>${escape(report.reportId)}</td><td>${renderList(
              sources
            )}</td></tr>""".stripMargin
        }
        .mkString("\n")
      s"""<table>
         |  <caption>Duplicate reports counted once</caption>
         |  <thead><tr><th scope="col">Receiver</th><th scope="col">Policy domain</th>
         |  <th scope="col">Report ID</th><th scope="col">Equivalent sources</th></tr></thead>
         |  <tbody>$rows</tbody>
         |</table>""".stripMargin
    }
  }

  private def renderDisputes(
      disputes: Vector[DmarcSelection.Disputed]
  ): String =
    if (disputes.isEmpty) ""
    else {
      s"""<section>
         |  <h2>Disputed reports</h2>
         |  <p>Copies disagree. The summary excludes these reports.</p>
         |  ${disputes.map(renderDispute).mkString("\n")}
         |</section>""".stripMargin
    }

  private case class EvidenceColumn(
      label: String,
      render: DmarcSelection.Candidate => String
  )

  private def renderDispute(dispute: DmarcSelection.Disputed): String = {
    val candidates = dispute.candidates
    val reports = candidates.map(_.report)
    val report = dispute.report
    val showDomain = reports.exists(_.policyDomain != report.policyDomain)
    val commonRows = candidates.tail.foldLeft(candidates.head.rowCounts) {
      (common, candidate) =>
        common.filter { case (row, occurrences) =>
          candidate.rowCounts.get(row).contains(occurrences)
        }
    }
    val columns = Vector(
      Option.when(
        reports.map(report => (report.begin, report.end)).distinct.size > 1
      )(
        EvidenceColumn(
          "Reporting window differs (UTC)",
          candidate => s"${candidate.report.begin} to ${candidate.report.end}"
        )
      ),
      Option.when(reports.map(_.publishedPolicy).distinct.size > 1)(
        EvidenceColumn(
          "Published policy differs",
          candidate => renderFields(candidate.report.publishedPolicy)
        )
      ),
      Option.when(candidates.exists(_.rowCounts != commonRows))(
        EvidenceColumn(
          "Counted rows differ",
          candidate => {
            val differingRows = candidate.report.rows.filterNot(row =>
              commonRows.contains(row.comparisonKey)
            )
            val rawCounts =
              differingRows.groupMapReduce(identity)(_ => 1)(_ + _)
            val evidence = differingRows.distinct.map(row =>
              renderRowEvidence(row, rawCounts(row))
            )
            renderList(evidence)
          }
        )
      )
    ).flatten
    val headings = columns
      .map(column => s"""<th scope="col">${column.label}</th>""")
      .mkString
    val rows = candidates
      .map { candidate =>
        val source = renderEvidenceSource(
          candidate.report.source,
          Option.when(showDomain)(candidate.report.policyDomain)
        )
        val evidence = columns
          .map(column => s"<td>${column.render(candidate)}</td>")
          .mkString
        s"<tr><td>$source</td><td>${candidate.observations}</td>$evidence</tr>"
      }
      .mkString("\n")
    s"""<table>
       |  <caption>${escape(report.receiver)} · ${escape(
        report.policyDomain
      )} · ${escape(report.reportId)}</caption>
       |  <thead><tr><th scope="col">Candidate source</th><th scope="col">Observations</th>$headings</tr></thead>
       |  <tbody>$rows</tbody>
       |</table>""".stripMargin
  }

  private def renderEvidenceSource(
      source: ReportSource,
      policyDomain: Option[String]
  ): String =
    escape(source.displayName) +
      policyDomain.fold("")(domain => s" (${escape(domain)})")

  private def renderRowEvidence(row: DmarcRow, occurrences: Int): String = {
    val alignment =
      s"DKIM aligned ${alignmentResult(row.alignedDkim)}, SPF aligned ${alignmentResult(row.alignedSpf)}"
    val disposition = row.disposition.fold("unreported")(escape)
    val repetition =
      if (occurrences == 1) "" else s", $occurrences identical rows"
    val evidence = Vector(
      s"Identifiers ${renderFields(row.identifiers)}",
      s"Policy override reasons ${renderList(row.overrideReasons.map(renderFields))}",
      s"Raw DKIM ${renderList(row.rawDkim.map(renderFields))}",
      s"Raw SPF ${renderList(row.rawSpf.map(renderFields))}"
    )
    s"${escape(row.sourceIp)}, ${row.count} observations$repetition, $alignment, disposition $disposition${renderList(evidence)}"
  }

  private def alignmentResult(aligned: Boolean): String =
    if (aligned) "pass" else "fail"

  private def renderFields(fields: Vector[DmarcField]): String =
    if (fields.isEmpty) "unreported"
    else
      fields
        .map { field =>
          val value =
            if (field.value.isEmpty) "unreported" else escape(field.value)
          val language = field.language.fold("")(name => s" (${escape(name)})")
          s"${escape(field.name)}$language = $value"
        }
        .mkString(", ")

  private def renderList(items: Vector[String]): String =
    if (items.isEmpty) "unreported"
    else items.map(item => s"<li>$item</li>").mkString("<ul>", "", "</ul>")

  private def renderSkipped(skipped: Seq[DmarcInputs.SkippedInput]): String =
    if (skipped.isEmpty) ""
    else {
      val rows = skipped
        .map { input =>
          s"<tr><td>${escape(input.source.displayName)}</td><td>${escape(input.reason)}</td></tr>"
        }
        .mkString("\n")
      s"""<p><strong>Partial results.</strong> Some inputs were skipped.</p>
         |<table>
         |  <caption>Skipped inputs</caption>
         |  <thead><tr><th scope="col">Source</th><th scope="col">Reason</th></tr></thead>
         |  <tbody>$rows</tbody>
         |</table>""".stripMargin
    }

  private def passRate(passes: BigInt, observations: BigInt): String =
    if (observations == 0) "unavailable"
    else {
      val percent = BigDecimal(passes * 100).bigDecimal
        .divide(BigDecimal(observations).bigDecimal, 1, RoundingMode.HALF_UP)
      s"$percent%"
    }

  private def escape(value: String): String =
    value
      .replace("&", "&amp;")
      .replace("<", "&lt;")
      .replace(">", "&gt;")
      .replace("\"", "&quot;")
      .replace("'", "&#39;")
}
