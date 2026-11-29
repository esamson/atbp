package ph.samson.atbp.dmarc

import zio.ZIO
import zio.test.*

import java.nio.charset.StandardCharsets.UTF_8

object DmarcEvidenceSpec extends ZIOSpecDefault {
  private def row(
      ip: String,
      count: Long,
      spf: String,
      dkim: String,
      authentication: String
  ): String =
    s"""<record><row><source_ip>$ip</source_ip><count>$count</count>
       |  <policy_evaluated><disposition>none</disposition><dkim>$dkim</dkim><spf>$spf</spf></policy_evaluated>
       |</row>$authentication</record>""".stripMargin

  private def report(
      receiver: String,
      id: String,
      begin: Long,
      end: Long,
      rows: String*
  ): String =
    s"""<feedback>
       |  <report_metadata><org_name>$receiver</org_name><report_id>$id</report_id>
       |    <date_range><begin>$begin</begin><end>$end</end></date_range>
       |  </report_metadata>
       |  <policy_published><domain>example.test</domain><p>none</p></policy_published>
       |  ${rows.mkString}
       |</feedback>""".stripMargin

  private def render(inputs: (ReportSource, String)*) =
    ZIO
      .foreach(inputs) { case (source, xml) =>
        DmarcXml.parseBytes(source, xml.getBytes(UTF_8))
      }
      .map(DmarcHtml.render)

  private def affectedRows(html: String): Vector[Vector[String]] = {
    val section =
      "(?s)<caption>Affected observation groups</caption>.*?<tbody>(.*?)</tbody>".r
    val row = "(?s)<tr>(.*?)</tr>".r
    val cell = "(?s)<td>(.*?)</td>".r
    section
      .findFirstMatchIn(html)
      .iterator
      .flatMap(section => row.findAllMatchIn(section.group(1)))
      .map(row => cell.findAllMatchIn(row.group(1)).map(_.group(1)).toVector)
      .toVector
  }

  override def spec = suite("DMARC affected observation evidence")(
    test(
      "orders full failures before partial passes and uses weighted record counts"
    ) {
      val rawDkim =
        """<auth_results>
          |  <dkim><domain>relay.example.test</domain><selector>beta</selector><result>pass</result></dkim>
          |  <dkim><domain>other.example.test</domain><selector>alpha</selector><result>fail</result></dkim>
          |</auth_results>""".stripMargin
      val synthetic = report(
        "Bramble Receiver",
        "four-outcomes",
        1740787200L,
        1740873600L,
        row("192.0.2.10", 5, "pass", "pass", ""),
        row("192.0.2.20", 2, "fail", "pass", ""),
        row("192.0.2.10", 4, "pass", "fail", ""),
        row("192.0.2.20", 1, "fail", "fail", rawDkim)
      )

      render(ReportSource("outcomes.xml") -> synthetic).map { html =>
        val groups = affectedRows(html)
        val failure = groups.headOption.getOrElse(Vector.empty)
        assertTrue(
          groups.map(_.take(10)) == Vector(
            Vector(
              "Full failure",
              "example.test",
              "Bramble Receiver",
              "2025-03-01T00:00:00Z",
              "2025-03-02T00:00:00Z",
              "192.0.2.20",
              "1",
              "fail",
              "fail",
              "outcomes.xml"
            ),
            Vector(
              "SPF-only pass",
              "example.test",
              "Bramble Receiver",
              "2025-03-01T00:00:00Z",
              "2025-03-02T00:00:00Z",
              "192.0.2.10",
              "4",
              "pass",
              "fail",
              "outcomes.xml"
            ),
            Vector(
              "DKIM-only pass",
              "example.test",
              "Bramble Receiver",
              "2025-03-01T00:00:00Z",
              "2025-03-02T00:00:00Z",
              "192.0.2.20",
              "2",
              "fail",
              "pass",
              "outcomes.xml"
            )
          ),
          failure.lift(10).contains("unreported"),
          failure
            .lift(11)
            .exists(
              _.contains(
                "domain = relay.example.test, result = pass, selector = beta"
              )
            ),
          failure
            .lift(11)
            .exists(
              _.contains(
                "domain = other.example.test, result = fail, selector = alpha"
              )
            )
        )
      }
    },
    test("shows original IPv6 spellings only for rows that disagree") {
      val compressed = report(
        "Bramble Receiver",
        "ipv6-count-dispute",
        1740787200L,
        1740873600L,
        row("2001:db8::1", 3, "fail", "fail", ""),
        row("2001:db8::fe", 11, "fail", "fail", "")
      )
      val expanded = compressed
        .replace(
          "2001:db8::1</source_ip><count>3",
          "2001:0DB8:0:0:0:0:0:1</source_ip><count>4"
        )
        .replace("2001:db8::fe", "2001:0DB8:0:0:0:0:0:FE")
      val originalAddress =
        compressed.replace("ipv6-count-dispute", "ipv6-address-dispute")
      val changedAddress =
        originalAddress.replace("2001:db8::1", "2001:0DB8:0:0:0:0:0:2")
      render(
        ReportSource("count-compressed.xml") -> compressed,
        ReportSource("count-expanded.xml") -> expanded,
        ReportSource("original-address.xml") -> originalAddress,
        ReportSource("changed-address.xml") -> changedAddress
      ).map { html =>
        assertTrue(
          html.contains("Disputed reports"),
          html.contains(
            "<td>count-compressed.xml</td><td>14</td><td><ul><li>2001:db8::1, 3 observations"
          ),
          html.contains(
            "<td>count-expanded.xml</td><td>15</td><td><ul><li>2001:0DB8:0:0:0:0:0:1, 4 observations"
          ),
          html.contains(
            "<td>original-address.xml</td><td>14</td><td><ul><li>2001:db8::1, 3 observations"
          ),
          html.contains(
            "<td>changed-address.xml</td><td>14</td><td><ul><li>2001:0DB8:0:0:0:0:0:2, 3 observations"
          ),
          !html.contains("2001:db8::fe"),
          !html.contains("2001:0DB8:0:0:0:0:0:FE")
        )
      }
    },
    test(
      "keeps source and UTC window attribution and shows escaped and missing raw details"
    ) {
      val rawSpf =
        """<auth_results><spf><domain>bounce.example.test</domain>
          |  <human_result>&lt;note&gt; &amp; &quot;café&quot;</human_result>
          |</spf></auth_results>""".stripMargin
      val receiver = "Juniper &amp; Co. &lt;MX&gt;"
      val early = report(
        receiver,
        "early",
        1740787200L,
        1740873600L,
        row("2001:db8::1", 3, "fail", "fail", rawSpf)
      )
      val late = report(
        receiver,
        "late",
        1740873600L,
        1740960000L,
        row("2001:db8::1", 3, "fail", "fail", "")
      )
      val dispute = early.replace(
        "<report_id>early</report_id>",
        "<report_id>disputed</report_id>"
      )

      render(
        ReportSource("late.xml") -> late,
        ReportSource("copy.xml") -> early,
        ReportSource(
          "archive & reports.zip",
          Some("members/<day>.xml")
        ) -> early,
        ReportSource("disputed-a.xml") -> dispute,
        ReportSource("disputed-b.xml") -> dispute.replace(
          "<count>3</count>",
          "<count>7</count>"
        )
      ).map { html =>
        val groups = affectedRows(html)
        val first = groups.headOption.getOrElse(Vector.empty)
        val second = groups.lift(1).getOrElse(Vector.empty)
        assertTrue(
          groups.size == 2,
          first.lift(2).contains(receiver),
          first.slice(3, 5) == Vector(
            "2025-03-01T00:00:00Z",
            "2025-03-02T00:00:00Z"
          ),
          second.slice(3, 5) == Vector(
            "2025-03-02T00:00:00Z",
            "2025-03-03T00:00:00Z"
          ),
          first
            .lift(9)
            .contains("archive &amp; reports.zip!/members/&lt;day&gt;.xml"),
          second.lift(9).contains("late.xml"),
          first
            .lift(10)
            .exists(_.contains("&lt;note&gt; &amp; &quot;café&quot;")),
          first.lift(10).exists(_.contains("result = unreported")),
          first.lift(11).contains("unreported"),
          second.drop(10) == Vector("unreported", "unreported"),
          !html.contains("<note>")
        )
      }
    }
  )
}
