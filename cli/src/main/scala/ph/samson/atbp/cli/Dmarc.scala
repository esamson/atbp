package ph.samson.atbp.cli

import ph.samson.atbp.dmarc.DmarcHtml
import ph.samson.atbp.dmarc.DmarcInputs
import ph.samson.atbp.dmarc.DmarcPublication
import zio.Console
import zio.Task
import zio.ZIO
import zio.cli.Args
import zio.cli.Command
import zio.cli.HelpDoc.*

import java.io.IOException
import java.net.URI
import java.nio.file.Path

case class Dmarc(directory: Path) extends ToolCommand {
  override def run(conf: Conf): Task[Unit] = execute

  private[cli] override def execute: Task[Unit] =
    runWith(
      DmarcPublication.openBrowser,
      DmarcInputs.list,
      DmarcPublication.live
    )

  private[cli] def runWith(
      openBrowser: URI => Task[Unit],
      listInputs: Path => Task[Vector[Path]],
      publication: DmarcPublication.Operations
  ): Task[Unit] =
    for {
      resolvedDirectory <- ZIO
        .attemptBlockingIO(directory.toRealPath())
        .mapError(error =>
          new IOException(
            s"Could not resolve directory $directory: ${error.getMessage}",
            error
          )
        )
      inputs <- DmarcInputs.read(resolvedDirectory, listInputs)
      output <- DmarcPublication.publish(
        resolvedDirectory,
        DmarcHtml.render(inputs.reports, inputs.skipped),
        publication
      )
      _ <- Console.printLine(output)
      _ <- openBrowser(output.toUri).mapError(error =>
        new IOException(
          s"Could not open report $output: ${error.getMessage}",
          error
        )
      )
    } yield ()
}

object Dmarc {
  private[cli] val extraArgumentUsage =
    "Expected at most one directory. Usage: atbp dmarc [<directory>]"

  private val directory =
    (Args.text(
      "directory"
    ) ?? "Directory to analyze. Defaults to the current directory.")
      .atLeast(0)
      .mapTry { paths =>
        require(paths.size <= 1, extraArgumentUsage)
        Path.of(paths.headOption.getOrElse("."))
      }

  val command: Command[Dmarc] =
    Command("dmarc", directory)
      .withHelp(
        blocks(
          h2("DMARC Aggregate Report Viewer"),
          p(
            "Read plain XML (.xml), gzip-compressed XML (.xml.gz), and XML members of ZIP archives (.zip)."
          ),
          p("Create or refresh dmarc-report.html and print its absolute path."),
          p(
            "Open the report with xdg-open on Linux or the default browser on other systems."
          )
        )
      )
      .map(Dmarc(_))
}
