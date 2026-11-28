package ph.samson.atbp.dmarc

import org.w3c.dom.Element
import org.xml.sax.helpers.DefaultHandler
import zio.Task
import zio.ZIO

import java.io.ByteArrayInputStream
import java.io.IOException
import java.io.InputStream
import java.nio.file.Files
import java.nio.file.Path
import java.time.Instant
import javax.xml.XMLConstants
import javax.xml.parsers.DocumentBuilderFactory

object DmarcXml {
  val DefaultMaxBytes: Int = 16 * 1024 * 1024

  def read(path: Path): Task[DmarcReport] =
    read(
      ReportSource(path.getFileName.toString),
      ZIO.attemptBlockingIO(Files.newInputStream(path)),
      DefaultMaxBytes
    )

  private[dmarc] def read(
      source: ReportSource,
      open: Task[InputStream],
      maxBytes: Int
  ): Task[DmarcReport] =
    ZIO.acquireReleaseWith(open)(stream =>
      ZIO.attemptBlockingIO(stream.close()).ignore
    ) { stream =>
      for {
        _ <- ZIO
          .fail(new IllegalArgumentException("invalid XML byte limit"))
          .when(maxBytes < 0 || maxBytes == Int.MaxValue)
        bytes <- ZIO.attemptBlockingIO(stream.readNBytes(maxBytes + 1))
        _ <- ZIO
          .fail(new IOException(s"XML exceeds the $maxBytes byte limit"))
          .when(bytes.length > maxBytes)
        report <- parseBytes(source, bytes)
      } yield report
    }

  private[dmarc] def parseBytes(
      source: ReportSource,
      bytes: Array[Byte]
  ): Task[DmarcReport] =
    ZIO
      .attemptBlocking(parse(source, bytes))
      .flatMap(result => ZIO.fromEither(result.left.map(new IOException(_))))

  private def parse(
      source: ReportSource,
      bytes: Array[Byte]
  ): Either[String, DmarcReport] = {
    val factory = DocumentBuilderFactory.newDefaultInstance()
    factory.setNamespaceAware(true)
    factory.setXIncludeAware(false)
    factory.setFeature(XMLConstants.FEATURE_SECURE_PROCESSING, true)
    factory.setFeature(
      "http://apache.org/xml/features/disallow-doctype-decl",
      true
    )
    factory.setFeature(
      "http://xml.org/sax/features/external-general-entities",
      false
    )
    factory.setFeature(
      "http://xml.org/sax/features/external-parameter-entities",
      false
    )
    factory.setAttribute(XMLConstants.ACCESS_EXTERNAL_DTD, "")
    factory.setAttribute(XMLConstants.ACCESS_EXTERNAL_SCHEMA, "")
    factory.setAttribute("jdk.xml.maxElementDepth", "64")

    val builder = factory.newDocumentBuilder()
    builder.setErrorHandler(new DefaultHandler)
    val feedback =
      builder.parse(new ByteArrayInputStream(bytes)).getDocumentElement

    for {
      _ <- Either.cond(
        feedback.getLocalName == "feedback",
        (),
        "expected a DMARC feedback document"
      )
      metadata <- requiredChild(feedback, "report_metadata")
      dateRange <- requiredChild(metadata, "date_range")
      policy <- requiredChild(feedback, "policy_published")
      begin <- requiredInstant(dateRange, "begin")
      end <- requiredInstant(dateRange, "end")
      _ <- Either.cond(
        !end.isBefore(begin),
        (),
        "report window ends before it begins"
      )
      receiver <- requiredText(metadata, "org_name")
      policyDomain <- requiredText(policy, "domain")
      reportId <- requiredText(metadata, "report_id")
      rows <- children(feedback, "record")
        .foldLeft[Either[String, Vector[DmarcRow]]](Right(Vector.empty)) {
          (rows, record) =>
            for {
              parsedRows <- rows
              row <- parseRow(record)
            } yield parsedRows :+ row
        }
    } yield DmarcReport(
      source,
      receiver,
      policyDomain,
      reportId,
      begin,
      end,
      rows
    )
  }

  private def parseRow(record: Element): Either[String, DmarcRow] =
    for {
      row <- requiredChild(record, "row")
      evaluated <- requiredChild(row, "policy_evaluated")
      sourceIp <- requiredText(row, "source_ip")
      count <- requiredLong(row, "count")
      _ <- Either.cond(count >= 0, (), "row count must be nonnegative")
      dkim <- aligned(evaluated, "dkim")
      spf <- aligned(evaluated, "spf")
    } yield DmarcRow(sourceIp, count, dkim, spf)

  private def children(parent: Element, name: String): Iterator[Element] =
    Iterator
      .unfold(Option(parent.getFirstChild))(
        _.map(node => node -> Option(node.getNextSibling))
      )
      .collect { case child: Element if child.getLocalName == name => child }

  private def requiredChild(
      parent: Element,
      name: String
  ): Either[String, Element] =
    children(parent, name)
      .nextOption()
      .toRight(s"missing ${parent.getLocalName}/$name")

  private def requiredText(
      parent: Element,
      name: String
  ): Either[String, String] =
    requiredChild(parent, name)
      .map(_.getTextContent.trim)
      .flatMap(value =>
        Either
          .cond(value.nonEmpty, value, s"empty ${parent.getLocalName}/$name")
      )

  private def requiredLong(
      parent: Element,
      name: String
  ): Either[String, Long] =
    requiredText(parent, name)
      .flatMap(
        _.toLongOption.toRight(
          s"invalid integer in ${parent.getLocalName}/$name"
        )
      )

  private def requiredInstant(
      parent: Element,
      name: String
  ): Either[String, Instant] =
    requiredLong(parent, name).flatMap { seconds =>
      if (
        seconds >= Instant.MIN.getEpochSecond && seconds <= Instant.MAX.getEpochSecond
      ) {
        Right(Instant.ofEpochSecond(seconds))
      } else {
        Left(s"invalid UTC timestamp in ${parent.getLocalName}/$name")
      }
    }

  private def aligned(
      evaluated: Element,
      name: String
  ): Either[String, Boolean] =
    requiredText(evaluated, name).flatMap {
      case "pass" => Right(true)
      case "fail" => Right(false)
      case _      => Left(s"invalid $name alignment result")
    }
}
