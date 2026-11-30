package ph.samson.atbp.dmarc

import zio.Task
import zio.UIO
import zio.ZIO

import java.io.ByteArrayOutputStream
import java.io.IOException
import java.io.InputStream
import java.nio.channels.FileChannel
import java.nio.file.Files
import java.nio.file.LinkOption.NOFOLLOW_LINKS
import java.nio.file.Path
import java.nio.file.StandardOpenOption.READ
import java.util.Locale
import java.util.zip.CRC32
import java.util.zip.GZIPInputStream
import scala.annotation.tailrec
import scala.jdk.CollectionConverters.*
import scala.util.Try

private[atbp] object DmarcInputs {
  case class Limits(
      maxInputBytes: Int,
      maxArchiveBytes: Long,
      maxArchiveEntries: Int,
      maxArchiveMetadataBytes: Int = 8 * 1024 * 1024
  ) {
    require(maxInputBytes > 0 && maxInputBytes < Int.MaxValue)
    require(maxArchiveBytes > 0 && maxArchiveEntries > 0)
    require(maxArchiveMetadataBytes > 0)
  }

  private val defaultLimits =
    Limits(DmarcXml.DefaultMaxBytes, 128L * 1024 * 1024, 1024)

  case class SkippedInput(source: ReportSource, reason: String)

  case class ReadResult(
      reports: Vector[DmarcReport],
      skipped: Vector[SkippedInput]
  ) {
    def ++(other: ReadResult): ReadResult =
      ReadResult(reports ++ other.reports, skipped ++ other.skipped)
  }

  private val empty = ReadResult(Vector.empty, Vector.empty)

  def list(directory: Path): Task[Vector[Path]] =
    withResource(ZIO.attemptBlockingIO(Files.list(directory))) { entries =>
      ZIO.attemptBlocking {
        entries
          .iterator()
          .asScala
          .filter { path =>
            val name = lowerName(path.getFileName.toString)
            (name.endsWith(".xml") || name.endsWith(".xml.gz") || name.endsWith(
              ".zip"
            )) &&
            Files.isRegularFile(path, NOFOLLOW_LINKS)
          }
          .toVector
          .sortBy(_.getFileName.toString)
      }
    }

  def read(
      directory: Path,
      listInputs: Path => Task[Vector[Path]]
  ): Task[ReadResult] = read(directory, listInputs, defaultLimits)

  def read(
      directory: Path,
      listInputs: Path => Task[Vector[Path]],
      limits: Limits
  ): Task[ReadResult] =
    read(
      directory,
      listInputs,
      limits,
      path =>
        ZIO.attemptBlockingIO(FileChannel.open(path, READ, NOFOLLOW_LINKS))
    )

  def read(
      directory: Path,
      listInputs: Path => Task[Vector[Path]],
      limits: Limits,
      openZip: Path => Task[FileChannel]
  ): Task[ReadResult] =
    for {
      inputs <- listInputs(directory).mapError(error =>
        new IOException(
          s"Could not read directory $directory: ${errorReason(error)}",
          error
        )
      )
      result <- ZIO.foldLeft(inputs)(empty)((result, path) =>
        readInput(path, limits, openZip).map(result ++ _)
      )
      _ <- ZIO
        .fail {
          val context = result.skipped.headOption.fold("")(skip =>
            s". ${skip.source.displayName}: ${skip.reason}"
          )
          new IllegalArgumentException(
            s"Found no usable DMARC reports in $directory$context"
          )
        }
        .when(result.reports.isEmpty)
    } yield result

  private def readInput(
      path: Path,
      limits: Limits,
      openZip: Path => Task[FileChannel]
  ): UIO[ReadResult] = {
    val source = ReportSource(path.getFileName.toString)
    val name = lowerName(source.fileName)
    val open = ZIO.attemptBlockingIO(Files.newInputStream(path))
    if (name.endsWith(".zip")) {
      withResource(openZip(path)) { file =>
        ZIO
          .attemptBlocking(DmarcZip.read(file, limits.maxArchiveMetadataBytes))
          .flatMap(ZIO.fromEither(_))
          .flatMap(zip => readArchive(zip, source, limits))
      }.catchAll(error => ZIO.succeed(skipped(source, errorReason(error))))
    } else {
      val report = if (name.endsWith(".xml.gz")) {
        withResource(open)(stream =>
          DmarcXml.read(
            source,
            ZIO.attemptBlockingIO(new GZIPInputStream(stream)),
            limits.maxInputBytes
          )
        )
      } else DmarcXml.read(source, open, limits.maxInputBytes)
      readReport(source, report)
    }
  }

  private def readArchive(
      zip: DmarcZip,
      archive: ReportSource,
      limits: Limits
  ): Task[ReadResult] =
    ZIO.attemptBlocking(zip.entries).flatMap { entries =>
      def readEntries(
          count: Int,
          remainingBytes: Long,
          result: ReadResult
      ): UIO[ReadResult] =
        ZIO
          .attemptBlocking(
            entries
              .nextOption()
              .fold[Either[IOException, Option[DmarcZip.Entry]]](Right(None))(
                _.map(Some(_))
              )
          )
          .flatMap(ZIO.fromEither(_))
          .foldZIO(
            error =>
              ZIO.succeed(result ++ skipped(archive, errorReason(error))),
            {
              case None        => ZIO.succeed(result)
              case Some(entry) =>
                val source = archive.copy(memberName = Some(entry.name))
                if (count >= limits.maxArchiveEntries) {
                  ZIO.succeed(
                    result ++ skipped(
                      source,
                      s"Reached the archive entry limit of ${limits.maxArchiveEntries}. Remaining entries were skipped."
                    )
                  )
                } else if (!lowerName(entry.name).endsWith(".xml")) {
                  readEntries(count + 1, remainingBytes, result)
                } else {
                  readMember(
                    zip,
                    entry,
                    remainingBytes.min(limits.maxInputBytes.toLong).toInt
                  ).flatMap {
                    case MemberRead.OverLimit(bytesRead)
                        if bytesRead > remainingBytes =>
                      ZIO.succeed(
                        result ++ skipped(
                          source,
                          s"Reached the archive expanded-byte limit of ${limits.maxArchiveBytes} bytes. Remaining entries were skipped."
                        )
                      )
                    case MemberRead.OverLimit(bytesRead) =>
                      readEntries(
                        count + 1,
                        remainingBytes - bytesRead,
                        result ++ skipped(
                          source,
                          s"XML exceeds the ${limits.maxInputBytes} byte limit"
                        )
                      )
                    case MemberRead.Failed(bytesRead, reason) =>
                      readEntries(
                        count + 1,
                        remainingBytes - bytesRead,
                        result ++ skipped(source, reason)
                      )
                    case MemberRead.Complete(bytes) =>
                      readReport(source, DmarcXml.parseBytes(source, bytes))
                        .flatMap(member =>
                          readEntries(
                            count + 1,
                            remainingBytes - bytes.length,
                            result ++ member
                          )
                        )
                  }
                }
            }
          )

      readEntries(0, limits.maxArchiveBytes, empty)
    }

  private enum MemberRead {
    case Complete(bytes: Array[Byte])
    case OverLimit(bytesRead: Int)
    case Failed(bytesRead: Int, reason: String)
  }

  private def readMember(
      zip: DmarcZip,
      entry: DmarcZip.Entry,
      byteLimit: Int
  ): UIO[MemberRead] =
    withResource(
      ZIO.attemptBlocking(zip.open(entry)).flatMap(ZIO.fromEither(_))
    )(input => ZIO.attemptBlocking(readMemberBytes(input, entry, byteLimit)))
      .catchAll(error => ZIO.succeed(MemberRead.Failed(0, errorReason(error))))

  private def readMemberBytes(
      input: InputStream,
      entry: DmarcZip.Entry,
      byteLimit: Int
  ): MemberRead = {
    val buffer = new Array[Byte](8192)
    val bytes = new ByteArrayOutputStream(byteLimit.min(buffer.length))
    val checksum = new CRC32()

    @tailrec
    def read(bytesRead: Int): MemberRead = {
      val remaining = byteLimit - bytesRead
      // Reading one extra byte distinguishes an exact fit from an unfinished member.
      Try(
        input.read(buffer, 0, buffer.length.min(remaining + 1))
      ).toEither match {
        case Left(error) => MemberRead.Failed(bytesRead, errorReason(error))
        case Right(-1)   =>
          if (bytesRead != entry.size || checksum.getValue != entry.crc) {
            MemberRead.Failed(bytesRead, "ZIP member size or checksum mismatch")
          } else MemberRead.Complete(bytes.toByteArray)
        case Right(length) if length > remaining =>
          MemberRead.OverLimit(bytesRead + length)
        case Right(length) =>
          bytes.write(buffer, 0, length)
          checksum.update(buffer, 0, length)
          read(bytesRead + length)
      }
    }

    read(0)
  }

  private def readReport(
      source: ReportSource,
      report: Task[DmarcReport]
  ): UIO[ReadResult] =
    report.fold(
      error => skipped(source, errorReason(error)),
      report => ReadResult(Vector(report), Vector.empty)
    )

  private def skipped(source: ReportSource, reason: String): ReadResult =
    ReadResult(Vector.empty, Vector(SkippedInput(source, reason)))

  private def withResource[A <: AutoCloseable, B](
      open: Task[A]
  )(use: A => Task[B]): Task[B] =
    ZIO.acquireReleaseWith(open)(resource =>
      ZIO.attemptBlocking(resource.close()).ignore
    )(use)

  private def errorReason(error: Throwable): String =
    Option(error.getMessage)
      .filter(_.nonEmpty)
      .getOrElse(error.getClass.getSimpleName)

  private def lowerName(name: String): String = name.toLowerCase(Locale.ROOT)
}
