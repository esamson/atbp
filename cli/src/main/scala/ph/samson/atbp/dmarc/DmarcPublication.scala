package ph.samson.atbp.dmarc

import zio.Task
import zio.ZIO

import java.awt.Desktop
import java.io.IOException
import java.net.URI
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files
import java.nio.file.NoSuchFileException
import java.nio.file.Path
import java.nio.file.StandardCopyOption.ATOMIC_MOVE
import java.nio.file.StandardCopyOption.REPLACE_EXISTING
import scala.jdk.CollectionConverters.*
import scala.util.Using

private[atbp] object DmarcPublication {
  case class Operations(
      write: (Path, String) => Task[Unit],
      move: (Path, Path) => Task[Unit]
  )

  val live: Operations = Operations(
    (path, content) =>
      ZIO.attemptBlockingIO(Files.writeString(path, content, UTF_8)).unit,
    (source, target) =>
      ZIO
        .attemptBlockingIO(
          Files.move(source, target, ATOMIC_MOVE, REPLACE_EXISTING)
        )
        .unit
  )

  def publish(
      directory: Path,
      html: String,
      operations: Operations
  ): Task[Path] = {
    val output = directory.resolve("dmarc-report.html")
    ZIO
      .acquireReleaseWith(
        ZIO.attemptBlockingIO(
          Files.createTempFile(directory, ".dmarc-report-", ".tmp")
        )
      )(temp =>
        ZIO
          .attemptBlockingIO(Files.deleteIfExists(temp))
          .tapError(error =>
            ZIO.logWarning(
              s"Could not remove temporary report $temp: ${error.getMessage}"
            )
          )
          .ignore
      ) { temp =>
        operations.write(temp, html) *> operations.move(temp, output).as(output)
      }
      .mapError(error =>
        new IOException(
          s"Could not publish $output: ${error.getMessage}",
          error
        )
      )
  }

  def openBrowser(uri: URI): Task[Unit] =
    ZIO.attempt(System.getProperty("os.name")).flatMap { osName =>
      if (osName.startsWith("Linux"))
        openLinuxBrowser(uri, builder => ZIO.attemptBlockingIO(builder.start()))
      else ZIO.attemptBlocking(Desktop.getDesktop.browse(uri))
    }

  private[atbp] def openLinuxBrowser(
      uri: URI,
      start: ProcessBuilder => Task[Process]
  ): Task[Unit] = openLinuxBrowser(uri, start, desktopFile)

  private[atbp] def openLinuxBrowser(
      uri: URI,
      start: ProcessBuilder => Task[Process],
      resolveBrowser: String => Task[Path]
  ): Task[Unit] =
    for {
      browser <- runDesktopCommand(
        new ProcessBuilder("xdg-settings", "get", "default-web-browser"),
        start
      )(process =>
        ZIO.attemptBlockingIO(
          Using.resource(process.getInputStream) { output =>
            new String(output.readAllBytes(), UTF_8).trim
          }
        )
      )
      _ <- ZIO
        .fail(new IOException("No default web browser is configured"))
        .when(browser.isEmpty)
      // GTK launches the desktop entry and exits once the launch is accepted.
      _ <- runDesktopCommand(
        new ProcessBuilder("gtk-launch", "--", browser, uri.toASCIIString)
          .redirectOutput(ProcessBuilder.Redirect.DISCARD),
        builder =>
          start(builder).mapError {
            case error: IOException if missingExecutable(error) =>
              new MissingGtk(error)
            case error => error
          }
      )(_ => ZIO.unit).catchSome { case _: MissingGtk =>
        resolveBrowser(browser).flatMap { desktop =>
          runDesktopCommand(
            new ProcessBuilder(
              "gio",
              "launch",
              desktop.toString,
              uri.toASCIIString
            )
              .redirectOutput(ProcessBuilder.Redirect.DISCARD),
            start
          )(_ => ZIO.unit)
        }
      }
    } yield ()

  private final class MissingGtk(cause: IOException) extends IOException(cause)

  private def missingExecutable(error: IOException): Boolean = error match {
    case _: NoSuchFileException => true
    case _                      =>
      Option(error.getMessage).exists(message =>
        message.contains("error=2,") || message.contains("error: 2 (")
      )
  }

  private def desktopFile(id: String): Task[Path] = ZIO
    .attemptBlockingIO {
      val home = sys.env
        .get("XDG_DATA_HOME")
        .filter(_.nonEmpty)
        .getOrElse(Path.of(sys.props("user.home"), ".local", "share").toString)
      val dirs = sys.env
        .get("XDG_DATA_DIRS")
        .filter(_.nonEmpty)
        .getOrElse("/usr/local/share:/usr/share")
      val roots =
        (home +: dirs.split(":").toSeq).map(Path.of(_, "applications"))
      findDesktopFile(id, roots)
    }
    .flatMap {
      case Some(path) => ZIO.succeed(path)
      case None       =>
        ZIO.fail(new IOException(s"Could not find desktop entry $id"))
    }

  private[atbp] def findDesktopFile(
      id: String,
      roots: Seq[Path]
  ): Option[Path] =
    roots.iterator
      .filter(Files.isDirectory(_))
      .flatMap { root =>
        Using.resource(Files.walk(root)) { entries =>
          entries
            .iterator()
            .asScala
            .find { path =>
              Files.isRegularFile(path) &&
              root.relativize(path).toString.replace('/', '-') == id
            }
            .toList
        }
      }
      .take(1)
      .toList
      .headOption

  private def runDesktopCommand[A](
      command: ProcessBuilder,
      start: ProcessBuilder => Task[Process]
  )(readOutput: Process => Task[A]): Task[A] = {
    val executable = command.command().getFirst
    command.redirectError(ProcessBuilder.Redirect.DISCARD)
    ZIO.acquireReleaseWith(start(command))(process =>
      ZIO.succeed(process.destroy())
    ) { process =>
      for {
        _ <- ZIO.attemptBlockingIO(process.getOutputStream.close())
        output <- readOutput(process)
        status <- ZIO.attemptBlockingInterrupt(process.waitFor())
        _ <- ZIO
          .fail(new IOException(s"$executable exited with status $status"))
          .when(status != 0)
      } yield output
    }
  }
}
