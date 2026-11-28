package ph.samson.atbp.dmarc

import zio.ZIO
import zio.test.*

import java.io.ByteArrayInputStream
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files
import java.util.concurrent.atomic.AtomicBoolean

object DmarcSummarySpec extends ZIOSpecDefault {

  private def row(ip: String, count: Int, dkim: String, spf: String): String =
    s"""<record>
       |  <row>
       |    <source_ip>$ip</source_ip>
       |    <count>$count</count>
       |    <policy_evaluated><disposition>none</disposition><dkim>$dkim</dkim><spf>$spf</spf></policy_evaluated>
       |  </row>
       |  <identifiers><header_from>example.test</header_from></identifiers>
       |  <auth_results>
       |    <dkim><domain>other.example.test</domain><selector>test</selector><result>pass</result></dkim>
       |    <spf><domain>other.example.test</domain><result>pass</result></spf>
       |  </auth_results>
       |</record>""".stripMargin

  private val reportXml =
    s"""<feedback>
       |  <report_metadata>
       |    <org_name>Fictional &lt;Receiver&gt; &amp; Co.</org_name>
       |    <email>dmarc@example.test</email>
       |    <report_id>synthetic-123</report_id>
       |    <date_range><begin>1735689600</begin><end>1735776000</end></date_range>
       |  </report_metadata>
       |  <policy_published><domain>example.test</domain><p>none</p></policy_published>
       |  ${row("192.0.2.10", 5, "pass", "pass")}
       |  ${row("192.0.2.10", 4, "fail", "pass")}
       |  ${row("192.0.2.20", 2, "pass", "fail")}
       |  ${row("192.0.2.20", 1, "fail", "fail")}
       |</feedback>""".stripMargin

  override def spec = suite("DMARC weighted summary")(
    test("uses receiver alignment for all four weighted outcomes") {
      ZIO.acquireReleaseWith(
        ZIO.attemptBlockingIO(Files.createTempFile("dmarc-synthetic-", ".xml"))
      )(path => ZIO.attemptBlockingIO(Files.delete(path)).orDie) { path =>
        for {
          _ <- ZIO.attemptBlockingIO(Files.writeString(path, reportXml, UTF_8))
          report <- DmarcXml.read(path)
          html = DmarcHtml.render(Seq(report))
        } yield assertTrue(
          report.reportId == "synthetic-123",
          report.rows.map(_.sourceIp) ==
            Vector("192.0.2.10", "192.0.2.10", "192.0.2.20", "192.0.2.20"),
          html.contains("<th scope=\"row\">Observations</th><td>12</td>"),
          html.contains("<th scope=\"row\">DMARC passes</th><td>11</td>"),
          html.contains("<th scope=\"row\">DMARC failures</th><td>1</td>"),
          html.contains("<th scope=\"row\">DMARC pass rate</th><td>91.7%</td>"),
          html.contains("<th scope=\"row\">Both aligned</th><td>5</td>"),
          html.contains("<th scope=\"row\">SPF only</th><td>4</td>"),
          html.contains("<th scope=\"row\">DKIM only</th><td>2</td>"),
          html.contains("<th scope=\"row\">Neither aligned</th><td>1</td>"),
          html.contains("Fictional &lt;Receiver&gt; &amp; Co."),
          !html.contains("Fictional <Receiver>"),
          html.contains("example.test"),
          html.contains("2025-01-01T00:00:00Z"),
          html.contains("2025-01-02T00:00:00Z")
        )
      }
    },
    test("rejects a document that declares a DTD and closes the stream") {
      val bytes = ("<!DOCTYPE feedback>\n" + reportXml).getBytes(UTF_8)
      val closed = new AtomicBoolean
      val input = new ByteArrayInputStream(bytes) {

        override def close(): Unit = {
          closed.set(true)
          super.close()
        }
      }
      DmarcXml
        .read(ReportSource("dtd.xml"), ZIO.succeed(input), bytes.length)
        .either
        .map(result =>
          assertTrue(
            result.left.exists(_.getMessage.contains("DOCTYPE")),
            closed.get()
          )
        )
    },
    test("accepts an input at its byte limit and rejects a larger input") {
      val bytes = reportXml.getBytes(UTF_8)
      def read(maxBytes: Int) = DmarcXml
        .read(
          ReportSource("limited.xml"),
          ZIO.succeed(new ByteArrayInputStream(bytes)),
          maxBytes
        )
        .either

      for {
        atLimit <- read(bytes.length)
        overLimit <- read(bytes.length - 1)
      } yield assertTrue(
        atLimit.isRight,
        overLimit.left.exists(_.getMessage.contains("byte limit"))
      )
    }
  )
}
