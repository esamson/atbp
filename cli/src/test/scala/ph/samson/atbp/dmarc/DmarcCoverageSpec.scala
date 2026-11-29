package ph.samson.atbp.dmarc

import zio.ZIO
import zio.test.*

import java.nio.charset.StandardCharsets.UTF_8

object DmarcCoverageSpec extends ZIOSpecDefault {
  private def row(
      ip: String,
      count: Long,
      dkim: String,
      spf: String,
      disposition: String
  ): String =
    s"""<record><row><source_ip>$ip</source_ip><count>$count</count>
       |  <policy_evaluated>$disposition<dkim>$dkim</dkim><spf>$spf</spf></policy_evaluated>
       |</row></record>""".stripMargin

  private def report(
      receiver: String,
      domain: String,
      id: String,
      begin: Long,
      end: Long,
      policy: String,
      rows: String*
  ): String =
    s"""<feedback>
       |  <report_metadata><org_name>$receiver</org_name><report_id>$id</report_id>
       |    <date_range><begin>$begin</begin><end>$end</end></date_range>
       |  </report_metadata>
       |  <policy_published><domain>$domain</domain>$policy</policy_published>
       |  ${rows.mkString}
       |</feedback>""".stripMargin

  private val firstWindow = report(
    "Aster &amp; Co.",
    "example.test",
    "aster-first",
    1735689600L,
    1735776000L,
    "<p>none</p><adkim>r</adkim>",
    row("192.0.2.10", 5, "pass", "pass", "<disposition>none</disposition>"),
    row("192.0.2.10", 4, "fail", "pass", "<disposition>none</disposition>"),
    row("192.0.2.20", 2, "pass", "fail", "<disposition>none</disposition>"),
    row("192.0.2.20", 1, "fail", "fail", "<disposition>reject</disposition>")
  )

  private val nextWindow = report(
    "Aster &amp; Co.",
    "example.test",
    "aster-next",
    1735776000L,
    1735862400L,
    "<p>reject</p><pct>50</pct><sp>quarantine</sp>",
    row(
      "192.0.2.30",
      6,
      "fail",
      "fail",
      "<disposition>quarantine</disposition>"
    )
  )

  private val otherReceiver = report(
    "Birch Receiver",
    "example.test",
    "birch-first",
    1735689600L,
    1735776000L,
    "<p>quarantine</p>",
    row("192.0.2.40", 12, "fail", "fail", ""),
    row("192.0.2.50", 6, "pass", "pass", "<disposition>none</disposition>")
  )

  private val otherDomain = report(
    "Aster &amp; Co.",
    "second.test",
    "aster-second-domain",
    1735689600L,
    1735776000L,
    "<p>none</p>",
    row("192.0.2.10", 11, "pass", "fail", "<disposition>none</disposition>")
  )

  private def render(inputs: (String, String)*) =
    ZIO
      .foreach(inputs) { case (name, xml) =>
        DmarcXml.parseBytes(ReportSource(name), xml.getBytes(UTF_8))
      }
      .map(DmarcHtml.render)

  private def tableRows(
      html: String,
      caption: String
  ): Vector[Vector[String]] = {
    val table =
      html.split(s"<caption>$caption</caption>", 2).lift(1).getOrElse("")
    val rowPattern = "(?s)<tr>(.*?)</tr>".r
    val cellPattern = "(?s)<td>(.*?)</td>".r
    rowPattern
      .findAllMatchIn(table.take(table.indexOf("</table>")))
      .map(row =>
        cellPattern.findAllMatchIn(row.group(1)).map(_.group(1)).toVector
      )
      .filter(_.nonEmpty)
      .toVector
  }

  override def spec = suite("DMARC coverage and policy evidence")(
    test("weights the two source IPs by row counts") {
      render("one.xml" -> firstWindow).map { html =>
        assertTrue(
          tableRows(html, "Source IP volumes") == Vector(
            Vector("example.test", "192.0.2.10", "9"),
            Vector("example.test", "192.0.2.20", "3")
          )
        )
      }
    },
    test(
      "keeps receiver totals and source volumes per domain with deterministic ties"
    ) {
      val dispute = firstWindow
        .replace("aster-first", "disputed")
        .replace("Aster &amp; Co.", "Unresolved Receiver")
        .replace("192.0.2.10", "192.0.2.99")
      render(
        "disputed-one.xml" -> dispute,
        "other-domain.xml" -> otherDomain,
        "birch.xml" -> otherReceiver,
        "next.xml" -> nextWindow,
        "first-copy.xml" -> firstWindow,
        "disputed-two.xml" -> dispute.replace(
          "<count>5</count>",
          "<count>8</count>"
        ),
        "first.xml" -> firstWindow
      ).map { html =>
        assertTrue(
          tableRows(html, "Receiver coverage") == Vector(
            Vector(
              "example.test",
              "Aster &amp; Co.",
              "2025-01-01T00:00:00Z",
              "2025-01-03T00:00:00Z",
              "2",
              "18",
              "11",
              "61.1%"
            ),
            Vector(
              "example.test",
              "Birch Receiver",
              "2025-01-01T00:00:00Z",
              "2025-01-02T00:00:00Z",
              "1",
              "18",
              "6",
              "33.3%"
            ),
            Vector(
              "second.test",
              "Aster &amp; Co.",
              "2025-01-01T00:00:00Z",
              "2025-01-02T00:00:00Z",
              "1",
              "11",
              "11",
              "100.0%"
            )
          ),
          tableRows(html, "Source IP volumes") == Vector(
            Vector("example.test", "192.0.2.40", "12"),
            Vector("example.test", "192.0.2.10", "9"),
            Vector("example.test", "192.0.2.30", "6"),
            Vector("example.test", "192.0.2.50", "6"),
            Vector("example.test", "192.0.2.20", "3"),
            Vector("second.test", "192.0.2.10", "11")
          )
        )
      }
    },
    test(
      "combines receiver coverage and IP volumes for policy-domain case variants"
    ) {
      val upper = firstWindow
        .replace("aster-first", "aster-uppercase")
        .replace(
          "<domain>example.test</domain>",
          "<domain>EXAMPLE.TEST</domain>"
        )
      render("lower.xml" -> firstWindow, "upper.xml" -> upper).map { html =>
        assertTrue(
          tableRows(html, "Receiver coverage") == Vector(
            Vector(
              "example.test",
              "Aster &amp; Co.",
              "2025-01-01T00:00:00Z",
              "2025-01-02T00:00:00Z",
              "2",
              "24",
              "22",
              "91.7%"
            )
          ),
          tableRows(html, "Source IP volumes") == Vector(
            Vector("example.test", "192.0.2.10", "18"),
            Vector("example.test", "192.0.2.20", "6")
          ),
          tableRows(html, "Published policies and observed dispositions")
            .map(cells => cells(4) -> cells.head)
            .toMap == Map(
            "aster-first" -> "example.test",
            "aster-uppercase" -> "EXAMPLE.TEST"
          )
        )
      }
    },
    test("combines distinct reports' IPv6 volumes across address spellings") {
      val compressed = report(
        "Aster Receiver",
        "example.test",
        "ipv6-compressed",
        1735689600L,
        1735776000L,
        "<p>none</p>",
        row("2001:db8::1", 3, "pass", "fail", "")
      )
      val expanded = compressed
        .replace("ipv6-compressed", "ipv6-expanded")
        .replace("2001:db8::1", "2001:0DB8:0:0:0:0:0:1")
      render("compressed.xml" -> compressed, "expanded.xml" -> expanded).map {
        html =>
          assertTrue(
            tableRows(html, "Source IP volumes") == Vector(
              Vector("example.test", "2001:db8:0:0:0:0:0:1", "6")
            )
          )
      }
    },
    test(
      "attributes policy changes and differing dispositions to receivers and UTC windows"
    ) {
      render(
        "next.xml" -> nextWindow,
        "birch.xml" -> otherReceiver,
        "first.xml" -> firstWindow
      ).map { html =>
        assertTrue(
          tableRows(
            html,
            "Published policies and observed dispositions"
          ) == Vector(
            Vector(
              "example.test",
              "Aster &amp; Co.",
              "2025-01-01T00:00:00Z",
              "2025-01-02T00:00:00Z",
              "aster-first",
              "adkim = r, p = none",
              "none = 11, reject = 1"
            ),
            Vector(
              "example.test",
              "Aster &amp; Co.",
              "2025-01-02T00:00:00Z",
              "2025-01-03T00:00:00Z",
              "aster-next",
              "p = reject, pct = 50, sp = quarantine",
              "quarantine = 6"
            ),
            Vector(
              "example.test",
              "Birch Receiver",
              "2025-01-01T00:00:00Z",
              "2025-01-02T00:00:00Z",
              "birch-first",
              "p = quarantine",
              "none = 6, unreported = 12"
            )
          )
        )
      }
    }
  )
}
