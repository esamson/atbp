package ph.samson.atbp.cli

import better.files.File
import ph.samson.atbp.dmarc.DmarcHtml
import ph.samson.atbp.dmarc.DmarcInputs
import ph.samson.atbp.dmarc.DmarcInputs.Limits
import ph.samson.atbp.dmarc.DmarcPublication
import ph.samson.atbp.dmarc.DmarcSummary
import zio.Ref
import zio.Task
import zio.ZIO
import zio.test.*

import java.io.ByteArrayOutputStream
import java.nio.ByteBuffer
import java.nio.ByteOrder.LITTLE_ENDIAN
import java.nio.channels.FileChannel
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.StandardCopyOption.REPLACE_EXISTING
import java.nio.file.StandardOpenOption.READ
import java.util.zip.CRC32
import java.util.zip.GZIPOutputStream
import java.util.zip.ZipEntry
import java.util.zip.ZipOutputStream
import scala.util.Using

object DmarcInputSpec extends ZIOSpecDefault {
  private def report(id: String, count: Int): String =
    s"""<feedback>
       |  <report_metadata><org_name>Synthetic Receiver</org_name><report_id>$id</report_id>
       |    <date_range><begin>1767225600</begin><end>1767311999</end></date_range>
       |  </report_metadata>
       |  <policy_published><domain>example.test</domain><p>none</p></policy_published>
       |  <record><row><source_ip>192.0.2.10</source_ip><count>$count</count>
       |    <policy_evaluated><disposition>none</disposition><dkim>pass</dkim><spf>fail</spf>
       |    </policy_evaluated></row></record>
       |</feedback>""".stripMargin

  private def withDirectory(use: Path => Task[TestResult]): Task[TestResult] =
    ZIO.acquireReleaseWith(
      ZIO.attemptBlocking(File.newTemporaryDirectory("dmarc-inputs"))
    )(file => ZIO.attemptBlocking(file.delete()).orDie)(dir => use(dir.path))

  private def plain(path: Path, xml: String): Task[Unit] =
    ZIO.attemptBlockingIO(Files.writeString(path, xml, UTF_8)).unit

  private def gzip(path: Path, xml: String): Task[Unit] =
    ZIO.attemptBlockingIO {
      val bytes = new ByteArrayOutputStream()
      Using.resource(new GZIPOutputStream(bytes))(_.write(xml.getBytes(UTF_8)))
      Files.write(path, bytes.toByteArray)
    }.unit

  private def zip(path: Path, entries: (String, String)*): Task[Unit] =
    writeZip(path, ZipEntry.DEFLATED, entries)

  private def writeZip(
      path: Path,
      method: Int,
      entries: Seq[(String, String)]
  ): Task[Unit] =
    ZIO.attemptBlockingIO {
      val bytes = new ByteArrayOutputStream()
      Using.resource(new ZipOutputStream(bytes)) { stream =>
        entries.foreach { case (name, xml) =>
          val data = xml.getBytes(UTF_8)
          val entry = new ZipEntry(name)
          entry.setMethod(method)
          if (method == ZipEntry.STORED) {
            val crc = new CRC32()
            crc.update(data)
            entry.setCrc(crc.getValue)
            entry.setSize(data.length)
          }
          stream.putNextEntry(entry)
          stream.write(data)
          stream.closeEntry()
        }
      }
      Files.write(path, bytes.toByteArray)
    }.unit

  private def scan(dir: Path, limits: Limits) =
    DmarcInputs.read(dir, DmarcInputs.list, limits)

  private val zip64EntryExtraSize = 28

  private def makeZip64(path: Path, comment: String): Task[Unit] =
    ZIO.attemptBlockingIO {
      val original = Files.readAllBytes(path)
      val legacyOffset = original.length - 22
      val legacy = ByteBuffer.wrap(original).order(LITTLE_ENDIAN)
      val count = legacy.getShort(legacyOffset + 10).toLong
      val size = legacy.getInt(legacyOffset + 12) + zip64EntryExtraSize
      val offset = legacy.getInt(legacyOffset + 16)
      val expanded = legacy.getInt(offset + 24).toLong
      val compressed = legacy.getInt(offset + 20).toLong
      val localOffset = legacy.getInt(offset + 42).toLong
      legacy
        .putInt(offset + 20, -1)
        .putInt(offset + 24, -1)
        .putInt(offset + 42, -1)
      legacy.putShort(offset + 30, zip64EntryExtraSize.toShort)
      val commentBytes = comment.getBytes(UTF_8)
      val result = ByteBuffer
        .allocate(
          original.length + zip64EntryExtraSize + 56 + 20 + commentBytes.length
        )
        .order(LITTLE_ENDIAN)
      result.put(original, 0, legacyOffset)
      result
        .putShort(1)
        .putShort(24)
        .putLong(expanded)
        .putLong(compressed)
        .putLong(localOffset)
      // Add a single-disk ZIP64 end record and locator ahead of the classic footer.
      result.putInt(0x06064b50).putLong(44).putShort(45).putShort(45)
      result
        .putInt(0)
        .putInt(0)
        .putLong(count)
        .putLong(count)
        .putLong(size)
        .putLong(offset)
      result
        .putInt(0x07064b50)
        .putInt(0)
        .putLong((legacyOffset + zip64EntryExtraSize).toLong)
        .putInt(1)
      result
        .putInt(0x06054b50)
        .putShort(0)
        .putShort(0)
        .putShort(-1)
        .putShort(-1)
      result
        .putInt(-1)
        .putInt(-1)
        .putShort(commentBytes.length.toShort)
        .put(commentBytes)
      Files.write(path, result.array())
    }.unit

  override def spec = suite("DMARC report inputs")(
    test("uses the same alignment and weighted counts for all three formats") {
      withDirectory { dir =>
        val xml = report("encoding", 5)
        for {
          _ <- plain(dir.resolve("plain.xml"), xml)
          _ <- gzip(dir.resolve("compressed.xml.gz"), xml)
          _ <- zip(dir.resolve("archive.zip"), "nested/record.XML" -> xml)
          inputs <- DmarcInputs.read(dir, DmarcInputs.list)
        } yield assertTrue(
          inputs.reports.map(_.source.displayName).toSet ==
            Set(
              "plain.xml",
              "compressed.xml.gz",
              "archive.zip!/nested/record.XML"
            ),
          inputs.reports.map(_.reportId) == Vector.fill(3)("encoding"),
          inputs.reports.forall(report =>
            DmarcSummary.from(Seq(report)).dkimOnly == 5
          ),
          inputs.skipped.isEmpty
        )
      }
    },
    test(
      "publishes and opens partial results with each skipped input and reason"
    ) {
      withDirectory { dir =>
        val archive = dir.resolve("mixed.zip")
        for {
          _ <- zip(
            archive,
            "first.xml" -> report("first", 2),
            "bad<&>.xml" -> "<feedback>",
            "notes.txt" -> "fictional notes",
            "nested/last.xml" -> report("last", 3)
          )
          _ <- plain(dir.resolve("malformed.xml"), "<feedback>")
          _ <- plain(dir.resolve("corrupt.zip"), "This is not a ZIP archive.")
          _ <- plain(
            dir.resolve("metadata-only.xml"),
            report("metadata-only", 1)
              .replaceFirst("(?s)<record>.*?</record>", "")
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
          entries <- ZIO.attemptBlockingIO(File(dir).list.map(_.name).toSet)
        } yield assertTrue(
          html.contains("Partial results"),
          html.contains("<th scope=\"row\">Reports</th><td>2</td>"),
          html.contains("<th scope=\"row\">Observations</th><td>5</td>"),
          html.contains("mixed.zip!/bad&lt;&amp;&gt;.xml"),
          html.contains("mixed.zip!/nested/last.xml"),
          html.contains("malformed.xml"),
          html.contains("corrupt.zip"),
          html.contains(
            "<td>metadata-only.xml</td><td>missing feedback/record</td>"
          ),
          html.contains("<th scope=\"col\">Reason</th>"),
          !html.contains("notes.txt"),
          entries == Set(
            "mixed.zip",
            "malformed.xml",
            "corrupt.zip",
            "metadata-only.xml",
            "dmarc-report.html"
          )
        )
      }
    },
    test(
      "accepts the exact input byte limit and skips larger files and members"
    ) {
      withDirectory { dir =>
        val xml = report("limit", 5)
        val cap = xml.getBytes(UTF_8).length
        for {
          _ <- plain(dir.resolve("plain.xml"), xml)
          _ <- plain(dir.resolve("big.xml"), xml + " ")
          _ <- gzip(dir.resolve("gzip.xml.gz"), xml)
          _ <- gzip(dir.resolve("big.xml.gz"), xml + " ")
          _ <- zip(
            dir.resolve("mixed.zip"),
            "big.xml" -> (xml + " "),
            "exact.xml" -> xml
          )
          result <- scan(dir, Limits(cap, cap.toLong * 4, 4))
        } yield assertTrue(
          result.reports.map(_.source.displayName).toSet ==
            Set("plain.xml", "gzip.xml.gz", "mixed.zip!/exact.xml"),
          result.skipped.map(_.source.displayName).toSet ==
            Set("big.xml", "big.xml.gz", "mixed.zip!/big.xml"),
          result.skipped.forall(_.reason.contains("byte limit"))
        )
      }
    },
    test(
      "accepts exact ZIP metadata and rejects larger metadata before indexing"
    ) {
      withDirectory { dir =>
        val exactName = "record.xml"
        // One fixed 46-byte central-directory header plus its ASCII filename.
        val cap = 46 + exactName.length
        val exact = dir.resolve("a-exact.zip")
        val oversized = dir.resolve("b-oversized.zip")
        for {
          _ <- zip(exact, exactName -> report("exact", 3))
          _ <- zip(oversized, s"a$exactName" -> report("oversized", 20))
          _ <- plain(dir.resolve("z-later.xml"), report("later", 4))
          opened <- Ref.make(Vector.empty[(Path, FileChannel)])
          inputs <- DmarcInputs.read(
            dir,
            DmarcInputs.list,
            Limits(2048, 8192, 4, maxArchiveMetadataBytes = cap),
            path =>
              ZIO
                .attemptBlockingIO(FileChannel.open(path, READ))
                .tap(file => opened.update(_ :+ (path -> file)))
          )
          handles <- opened.get
          html = DmarcHtml.render(inputs.reports, inputs.skipped)
        } yield assertTrue(
          handles.map(_._1) == Vector(exact, oversized),
          handles.forall { case (_, file) => !file.isOpen },
          inputs.reports.map(_.reportId) == Vector("exact", "later"),
          DmarcSummary.from(inputs.reports).observations == 7,
          inputs.skipped.map(_.source.displayName) == Vector("b-oversized.zip"),
          html.contains("Partial results"),
          html.contains("archive metadata limit"),
          inputs.skipped.forall(
            _.reason.contains("before parsing the ZIP central directory")
          )
        )
      }
    },
    test("reads only the opened archive when its pathname is replaced") {
      withDirectory { dir =>
        val archive = dir.resolve("a-original.zip")
        val replacement = dir.resolve("replacement.tmp")
        val name = "record.xml"
        val limits =
          Limits(2048, 8192, 4, maxArchiveMetadataBytes = 46 + name.length)
        for {
          _ <- zip(archive, name -> report("original", 3))
          _ <- zip(replacement, s"a$name" -> report("replacement", 20))
          _ <- plain(dir.resolve("z-later.xml"), report("later", 4))
          opened <- Ref.make(Option.empty[FileChannel])
          inputs <- DmarcInputs.read(
            dir,
            DmarcInputs.list,
            limits,
            path =>
              ZIO.attemptBlockingIO(FileChannel.open(path, READ)).flatMap {
                file =>
                  ZIO
                    .attemptBlockingIO(
                      Files.move(replacement, path, REPLACE_EXISTING)
                    )
                    .tapError(_ => ZIO.attemptBlockingIO(file.close()).ignore)
                    .as(file)
                    .tap(file => opened.set(Some(file)))
              }
          )
          handle <- opened.get
        } yield assertTrue(
          inputs.reports.map(_.reportId) == Vector("original", "later"),
          DmarcSummary.from(inputs.reports).observations == 7,
          inputs.skipped.isEmpty,
          handle.exists(!_.isOpen)
        )
      }
    },
    test(
      "applies the same metadata budget to ZIP64 with an archive comment"
    ) {
      withDirectory { dir =>
        val archive = dir.resolve("a-zip64.zip")
        val name = "zip64.xml"
        val cap = 46 + name.length + zip64EntryExtraSize
        val limits = Limits(2048, 8192, 4, maxArchiveMetadataBytes = cap)
        for {
          _ <- zip(archive, name -> report("zip64", 5))
          _ <- makeZip64(archive, "f".repeat(65535))
          _ <- plain(dir.resolve("z-later.xml"), report("later", 4))
          exact <- scan(dir, limits)
          oversized <- scan(dir, limits.copy(maxArchiveMetadataBytes = cap - 1))
        } yield assertTrue(
          exact.reports.map(_.reportId) == Vector("zip64", "later"),
          exact.skipped.isEmpty,
          oversized.reports.map(_.reportId) == Vector("later"),
          oversized.skipped.map(_.source.displayName) == Vector("a-zip64.zip"),
          oversized.skipped.forall(_.reason.contains("archive metadata limit"))
        )
      }
    },
    test("skips a stored member with a bad CRC and reads the next member") {
      withDirectory { dir =>
        val archive = dir.resolve("a-stored.zip")
        for {
          _ <- writeZip(
            archive,
            ZipEntry.STORED,
            Seq("bad.xml" -> report("bad", 20), "good.xml" -> report("good", 3))
          )
          _ <- ZIO.attemptBlockingIO {
            val bytes = Files.readAllBytes(archive)
            val zip = ByteBuffer.wrap(bytes).order(LITTLE_ENDIAN)
            val centralOffset = zip.getInt(bytes.length - 22 + 16)
            val crcOffset = centralOffset + 16
            zip.putInt(crcOffset, zip.getInt(crcOffset) ^ 1)
            Files.write(archive, bytes)
          }
          inputs <- scan(dir, Limits(2048, 8192, 4))
        } yield assertTrue(
          inputs.reports.map(_.reportId) == Vector("good"),
          inputs.skipped.map(_.source.displayName) == Vector(
            "a-stored.zip!/bad.xml"
          ),
          inputs.skipped.forall(_.reason.contains("checksum mismatch"))
        )
      }
    },
    test(
      "stops midway at the archive expansion limit and keeps completed reports"
    ) {
      withDirectory { dir =>
        val first = report("first", 2)
        val second = report("second", 3)
        val expandedLimit = first.getBytes(UTF_8).length.toLong + second
          .getBytes(UTF_8)
          .length / 2
        for {
          _ <- zip(
            dir.resolve("a-budget.zip"),
            "first.xml" -> first,
            "unfinished.xml" -> second,
            "unread.xml" -> report("unread", 9)
          )
          _ <- plain(dir.resolve("z-later.xml"), report("later", 4))
          result <- scan(dir, Limits(2048, expandedLimit, 4))
          html = DmarcHtml.render(result.reports, result.skipped)
        } yield assertTrue(
          result.reports.map(_.reportId) == Vector("first", "later"),
          DmarcSummary.from(result.reports).observations == 6,
          result.skipped.map(_.source.displayName) == Vector(
            "a-budget.zip!/unfinished.xml"
          ),
          html.contains("Partial results"),
          html.contains("a-budget.zip!/unfinished.xml"),
          html.contains("archive expanded-byte limit")
        )
      }
    },
    test(
      "counts ignored ZIP entries and stops before processing the next entry"
    ) {
      withDirectory { dir =>
        val first = report("first", 2)
        val last = report("last", 3)
        val exactBytes = (first + last).getBytes(UTF_8).length.toLong
        for {
          _ <- zip(
            dir.resolve("a-entries.zip"),
            "ignore.txt" -> "notes".repeat(500),
            "first.xml" -> first,
            "unread.xml" -> last
          )
          _ <- plain(dir.resolve("z-later.xml"), report("later", 4))
          limited <- scan(dir, Limits(2048, exactBytes, 2))
          exact <- scan(dir, Limits(2048, exactBytes, 3))
          html = DmarcHtml.render(limited.reports, limited.skipped)
        } yield assertTrue(
          limited.reports.map(_.reportId) == Vector("first", "later"),
          DmarcSummary.from(limited.reports).observations == 6,
          limited.skipped.map(_.source.displayName) == Vector(
            "a-entries.zip!/unread.xml"
          ),
          html.contains("Partial results"),
          html.contains("a-entries.zip!/unread.xml"),
          html.contains("archive entry limit"),
          exact.reports.map(_.reportId) == Vector("first", "last", "later"),
          exact.skipped.isEmpty
        )
      }
    }
  )
}
