package ph.samson.atbp.dmarc

import java.math.RoundingMode

object DmarcHtml {
  def render(reports: Seq[DmarcReport]): String = render(reports, Seq.empty)

  private[atbp] def render(
      reports: Seq[DmarcReport],
      skipped: Seq[DmarcInputs.SkippedInput]
  ): String = {
    val summary = DmarcSummary.from(reports)
    val totals = Seq(
      "Reports" -> reports.size.toString,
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

    val windows = reports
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
       |</body>
       |</html>
       |""".stripMargin
  }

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
