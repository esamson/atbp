package ph.samson.atbp.cli

import better.files.File
import ph.samson.atbp.dmarc.DmarcHtml
import ph.samson.atbp.dmarc.DmarcInputs
import ph.samson.atbp.dmarc.DmarcPublication
import ph.samson.atbp.dmarc.DmarcReport
import ph.samson.atbp.dmarc.DmarcXml
import zio.Ref
import zio.Task
import zio.ZIO
import zio.test.*

import java.nio.charset.StandardCharsets.UTF_16
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files
import java.nio.file.Path
import java.util.zip.GZIPOutputStream
import java.util.zip.ZipEntry
import java.util.zip.ZipOutputStream
import scala.util.Using

object DmarcDuplicateSpec extends ZIOSpecDefault {
  private def report(
      receiver: String,
      domain: String,
      id: String,
      policy: String,
      rows: String*
  ): String =
    s"""<feedback>
       |  <report_metadata><org_name>$receiver</org_name><report_id>$id</report_id>
       |    <date_range><begin>1767225600</begin><end>1767311999</end></date_range>
       |  </report_metadata>
       |  <policy_published><domain>$domain</domain><p>$policy</p><pct>90</pct></policy_published>
       |  ${rows.mkString("\n  ")}
       |</feedback>""".stripMargin

  private def row(
      ip: String,
      count: Int,
      dkim: String,
      selector: String
  ): String =
    s"""<record><row><source_ip>$ip</source_ip><count>$count</count>
       |  <policy_evaluated><disposition>none</disposition><dkim>$dkim</dkim><spf>fail</spf></policy_evaluated>
       |</row><identifiers><header_from>example.test</header_from></identifiers>
       |<auth_results><dkim><domain>example.test</domain><selector>$selector</selector><result>pass</result></dkim>
       |</auth_results></record>""".stripMargin

  private def candidate(
      id: String,
      count: Int,
      policy: String,
      selector: String
  ): String =
    report(
      "Fictional Receiver",
      "example.test",
      id,
      policy,
      row("192.0.2.10", count, "pass", selector)
    )

  private def withDirectory(use: Path => Task[TestResult]): Task[TestResult] =
    ZIO.acquireReleaseWith(
      ZIO.attemptBlocking(File.newTemporaryDirectory("dmarc-duplicates"))
    )(file => ZIO.attemptBlocking(file.delete()).orDie)(dir => use(dir.path))

  private def plain(path: Path, xml: String): Task[Unit] =
    ZIO.attemptBlockingIO(Files.writeString(path, xml, UTF_8)).unit

  private def parse(dir: Path, name: String, xml: String): Task[DmarcReport] = {
    val path = dir.resolve(name)
    plain(path, xml) *> DmarcXml.read(path)
  }

  private def total(html: String, label: String, value: String): Boolean =
    html.contains(s"""<th scope="row">$label</th><td>$value</td>""")

  override def spec = suite("DMARC duplicate reports")(
    test(
      "keeps only the undisputed baseline in the totals regardless of input order"
    ) {
      withDirectory { dir =>
        val disputedId = "one-disputed-identity"
        val baselineRows = Seq(
          row("192.0.2.20", 3, "pass", "base"),
          row("192.0.2.20", 1, "fail", "base")
        )
        for {
          baseline <- parse(
            dir,
            "base.xml",
            report(
              "Fictional Receiver",
              "example.test",
              "baseline",
              "none",
              baselineRows*
            )
          )
          twelve <- parse(
            dir,
            "a<&>.xml",
            candidate(disputedId, 12, "none", "test")
          )
          fifteen <- parse(
            dir,
            "b.xml",
            candidate(disputedId, 15, "none", "test")
          )
          candidates = Seq(twelve, baseline, fifteen)
          html = DmarcHtml.render(candidates)
        } yield assertTrue(
          html == DmarcHtml.render(candidates.reverse),
          total(html, "Reports", "1"),
          total(html, "Observations", "4"),
          total(html, "DMARC passes", "3"),
          total(html, "DMARC pass rate", "75.0%"),
          html.contains("Disputed reports"),
          html.sliding(disputedId.length).count(_ == disputedId) == 1,
          html.contains("a&lt;&amp;&gt;.xml"),
          html.contains("b.xml"),
          html.contains("<td>12</td>"),
          html.contains("<td>15</td>"),
          html.contains("Counted rows differ")
        )
      }
    },
    test(
      "shows differing policy and raw authentication values even with equal counts"
    ) {
      withDirectory { dir =>
        for {
          p1 <- parse(
            dir,
            "policy-one.xml",
            candidate("policy", 12, "quarantine", "same")
          )
          p2 <- parse(
            dir,
            "policy-two.xml",
            candidate("policy", 12, "reject", "same")
          )
          d1 <- parse(
            dir,
            "dkim-one.xml",
            candidate("raw", 7, "none", "winter")
          )
          d2 <- parse(
            dir,
            "dkim-two.xml",
            candidate("raw", 7, "none", "summer&lt;&amp;&gt;")
          )
          html = DmarcHtml.render(Seq(p1, d1, p2, d2))
        } yield assertTrue(
          total(html, "Reports", "0"),
          total(html, "DMARC pass rate", "unavailable"),
          html.contains("Published policy differs"),
          html.contains("quarantine"),
          html.contains("reject"),
          html.contains("Counted rows differ"),
          html.contains("selector"),
          html.contains("winter"),
          html.contains("summer&lt;&amp;&gt;"),
          !html.contains("summer<&>")
        )
      }
    },
    test(
      "counts equivalent parsed copies from each encoding and reordered rows once"
    ) {
      withDirectory { dir =>
        val first = row("192.0.2.10", 5, "pass", "test")
        val second = row("192.0.2.20", 1, "fail", "test")
        val xml = report(
          "Fictional Receiver",
          "example.test",
          "equivalent",
          "none",
          first,
          first,
          second
        )
        val reordered = report(
          "Fictional Receiver",
          "example.test",
          "equivalent",
          "none",
          second,
          first,
          first
        ).replace("<p>none</p><pct>90</pct>", "<pct> 90 </pct><p>none</p>")
        val utf16Xml =
          "<?xml version=\"1.0\" encoding=\"UTF-16\"?>\n" + reordered
        for {
          _ <- plain(dir.resolve("original.xml"), xml)
          _ <- ZIO.attemptBlockingIO {
            Using.resource(
              new GZIPOutputStream(
                Files.newOutputStream(dir.resolve("copy.xml.gz"))
              )
            )(
              _.write(utf16Xml.getBytes(UTF_16))
            )
          }
          _ <- ZIO.attemptBlockingIO {
            Using.resource(
              new ZipOutputStream(
                Files.newOutputStream(dir.resolve("copies.zip"))
              )
            ) { stream =>
              stream.putNextEntry(new ZipEntry("nested/report.xml"))
              stream.write(xml.getBytes(UTF_8))
              stream.closeEntry()
            }
          }
          inputs <- DmarcInputs.read(dir, DmarcInputs.list)
          html = DmarcHtml.render(inputs.reports)
        } yield assertTrue(
          inputs.reports.size == 3,
          total(html, "Reports", "1"),
          total(html, "Observations", "11"),
          html.contains("Duplicate reports"),
          html.contains("original.xml"),
          html.contains("copy.xml.gz"),
          html.contains("copies.zip!/nested/report.xml"),
          !html.contains("Disputed reports")
        )
      }
    },
    test("counts equivalent copies with policy-domain case variants once") {
      withDirectory { dir =>
        val lower = candidate("domain-copy", 3, "none", "test")
        val upper = lower.replace(
          "<domain>example.test</domain><p>",
          "<domain>EXAMPLE.TEST</domain><p>"
        )
        for {
          first <- parse(dir, "lower.xml", lower)
          second <- parse(dir, "upper.xml", upper)
          html = DmarcHtml.render(Seq(first, second))
        } yield assertTrue(
          total(html, "Reports", "1"),
          total(html, "Observations", "3"),
          html.contains("Duplicate reports counted once"),
          html.contains("lower.xml (example.test)"),
          html.contains("upper.xml (EXAMPLE.TEST)"),
          !html.contains("Disputed reports")
        )
      }
    },
    test(
      "disputes copies with policy-domain case variants and different counts"
    ) {
      withDirectory { dir =>
        val reportId = "domain-case-dispute"
        val lower = candidate(reportId, 3, "none", "test")
        val upper = lower
          .replace(
            "<domain>example.test</domain><p>",
            "<domain>EXAMPLE.TEST</domain><p>"
          )
          .replace("<count>3</count>", "<count>4</count>")
        for {
          first <- parse(dir, "lower.xml", lower)
          second <- parse(dir, "upper.xml", upper)
          html = DmarcHtml.render(Seq(first, second))
        } yield assertTrue(
          total(html, "Reports", "0"),
          total(html, "Observations", "0"),
          html.contains("Disputed reports"),
          html.sliding(reportId.length).count(_ == reportId) == 1,
          html.contains("<td>lower.xml (example.test)</td><td>3</td>"),
          html.contains("<td>upper.xml (EXAMPLE.TEST)</td><td>4</td>")
        )
      }
    },
    test("counts copies with equivalent IPv6 spellings once") {
      withDirectory { dir =>
        val compressed = candidate("ipv6-copy", 3, "none", "test")
          .replace("192.0.2.10", "2001:db8::1")
        val expanded =
          compressed.replace("2001:db8::1", "2001:0DB8:0:0:0:0:0:1")
        for {
          first <- parse(dir, "compressed.xml", compressed)
          second <- parse(dir, "expanded.xml", expanded)
          html = DmarcHtml.render(Seq(first, second))
        } yield assertTrue(
          total(html, "Reports", "1"),
          total(html, "Observations", "3"),
          html.contains("Duplicate reports counted once"),
          html.contains("compressed.xml"),
          html.contains("expanded.xml"),
          !html.contains("Disputed reports")
        )
      }
    },
    test(
      "treats the same report ID under a different receiver or policy domain independently"
    ) {
      withDirectory { dir =>
        val sameId = "used-several-times"
        val a = row("192.0.2.10", 4, "pass", "test")
        val b = row("192.0.2.20", 8, "fail", "alt")
        for {
          first <- parse(
            dir,
            "one.xml",
            report("Fictional Receiver", "example.test", sameId, "none", a)
          )
          second <- parse(
            dir,
            "two.xml",
            report("Another Receiver", "example.test", sameId, "none", b)
          )
          third <- parse(
            dir,
            "three.xml",
            report("Fictional Receiver", "else.example.test", sameId, "none", b)
          )
          html = DmarcHtml.render(Seq(first, second, third))
        } yield assertTrue(
          total(html, "Reports", "3"),
          total(html, "Observations", "20"),
          !html.contains("Disputed reports"),
          !html.contains("Duplicate reports")
        )
      }
    },
    test("publishes and opens a disputes-only directory") {
      withDirectory { dir =>
        for {
          _ <- plain(
            dir.resolve("first.xml"),
            candidate("open-dispute", 12, "none", "test")
          )
          _ <- plain(
            dir.resolve("second.xml"),
            candidate("open-dispute", 15, "none", "test")
          )
          opened <- Ref.make(Option.empty[String])
          _ <- Dmarc(dir).runWith(
            uri =>
              ZIO
                .attemptBlockingIO(Files.readString(Path.of(uri), UTF_8))
                .flatMap(html => opened.set(Some(html))),
            DmarcInputs.list,
            DmarcPublication.live
          )
          html <- opened.get.someOrFail(new Exception("report was not opened"))
        } yield assertTrue(
          total(html, "Reports", "0"),
          total(html, "Observations", "0"),
          total(html, "DMARC pass rate", "unavailable"),
          html.contains("Disputed reports"),
          html.contains("open-dispute")
        )
      }
    }
  )
}
