package ph.samson.atbp.dmarc

import zio.Task
import zio.ZIO

import java.io.IOException
import java.nio.file.Files
import java.nio.file.LinkOption.NOFOLLOW_LINKS
import java.nio.file.Path
import java.util.Locale
import scala.jdk.CollectionConverters.*

private[atbp] object DmarcInputs {
  def list(directory: Path): Task[Vector[Path]] =
    ZIO.acquireReleaseWith(ZIO.attemptBlockingIO(Files.list(directory)))(
      entries => ZIO.attemptBlocking(entries.close()).ignore
    ) { entries =>
      ZIO.attemptBlocking {
        entries
          .iterator()
          .asScala
          .filter(path =>
            path.getFileName.toString
              .toLowerCase(Locale.ROOT)
              .endsWith(".xml") &&
              Files.isRegularFile(path, NOFOLLOW_LINKS)
          )
          .toVector
          .sortBy(_.getFileName.toString)
      }
    }

  def read(
      directory: Path,
      listInputs: Path => Task[Vector[Path]]
  ): Task[Vector[DmarcReport]] =
    for {
      inputs <- listInputs(directory).mapError(error =>
        new IOException(
          s"Could not read directory $directory: ${error.getMessage}",
          error
        )
      )
      candidates <- ZIO.foreach(inputs)(path => DmarcXml.read(path).either)
      reports = candidates.collect { case Right(report) => report }
      _ <- ZIO
        .fail(
          new IllegalArgumentException(
            s"Found no usable DMARC reports in $directory"
          )
        )
        .when(reports.isEmpty)
    } yield reports
}
