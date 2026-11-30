package ph.samson.atbp.cli

import better.files.File
import ph.samson.atbp.dmarc.DmarcInputs
import ph.samson.atbp.dmarc.DmarcPublication
import zio.Duration
import zio.ExitCode
import zio.Ref
import zio.Task
import zio.ZIO
import zio.cli.CliApp
import zio.cli.CliConfig
import zio.cli.CommandDirective
import zio.cli.HelpDoc.Span.text
import zio.test.*

import java.io.IOException
import java.net.URI
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files
import java.nio.file.Path
import scala.jdk.CollectionConverters.*

object DmarcCommandSpec extends ZIOSpecDefault {
  private val inputName = "fictional report.xml"
  private val oldHtml = "Previously generated report"
  private val xml =
    """<feedback>
      |  <report_metadata>
      |    <org_name>Fictional Réceiver</org_name><report_id>test-01</report_id>
      |    <date_range><begin>1767225600</begin><end>1767311999</end></date_range>
      |  </report_metadata>
      |  <policy_published><domain>example.test</domain><p>none</p></policy_published>
      |  <record><row><source_ip>192.0.2.10</source_ip><count>5</count>
      |    <policy_evaluated><disposition>none</disposition><dkim>pass</dkim><spf>pass</spf>
      |    </policy_evaluated></row></record>
      |</feedback>""".stripMargin

  private def parse(args: String*): Task[Dmarc] =
    Main.atbp.parse(List("atbp", "dmarc") ++ args, CliConfig.default).flatMap {
      case CommandDirective.UserDefined(_, (_, command: Dmarc)) =>
        ZIO.succeed(command)
      case _ => ZIO.fail(new Exception("expected the registered DMARC command"))
    }

  private def withDirectory(use: Path => Task[TestResult]): Task[TestResult] =
    ZIO.acquireReleaseWith(
      ZIO.attemptBlocking(File.newTemporaryDirectory("dmarc reports "))
    )(file => ZIO.attemptBlocking(file.delete()).orDie)(dir =>
      ZIO.attemptBlockingIO(dir.path.toRealPath()).flatMap(use)
    )

  private def write(path: Path, content: String): Task[Unit] =
    ZIO.attemptBlockingIO(Files.writeString(path, content, UTF_8)).unit

  private def read(path: Path): Task[String] =
    ZIO.attemptBlockingIO(Files.readString(path, UTF_8))

  private def directoryEntries(dir: Path): Task[Set[String]] =
    ZIO.attemptBlockingIO(File(dir).list.map(_.name).toSet)

  private def runAndCaptureExit(run: Task[Unit]): Task[Option[ExitCode]] =
    for {
      exitCode <- Ref.make(Option.empty[ExitCode])
      _ <- Main.handleRunFailure(run, code => exitCode.set(Some(code)))
      code <- exitCode.get
    } yield code

  private def runWith(
      directory: Path,
      opener: URI => Task[Unit],
      publication: DmarcPublication.Operations
  ): Task[Unit] =
    Dmarc(directory).runWith(opener, DmarcInputs.list, publication)

  private def shell(script: String): Task[Process] =
    ZIO.attemptBlockingIO(new ProcessBuilder("sh", "-c", script).start())

  override def spec = suite("DMARC command")(
    test("registers the command with an optional directory and useful help") {
      withDirectory { dir =>
        val cwd = Path.of("").toAbsolutePath.normalize()
        val relative = cwd.relativize(dir)
        for {
          default <- parse()
          fromRelative <- parse(relative.toString)
          fromAbsolute <- parse(dir.toString)
          withQuiet <- Main.atbp.parse(
            List("atbp", "--quiet", "dmarc", dir.toString),
            CliConfig.default
          )
          help <- Main.atbp.parse(
            List("atbp", "dmarc", "--help"),
            CliConfig.default
          )
        } yield {
          val text = Dmarc.command.helpDoc.toPlaintext(color = false)
          assertTrue(
            default.directory.toAbsolutePath.normalize() == cwd,
            !fromRelative.directory.isAbsolute,
            fromRelative.directory.toAbsolutePath.normalize() == dir,
            fromAbsolute.directory == dir,
            withQuiet == CommandDirective
              .userDefined(Nil, ((false, true), fromAbsolute)),
            help match {
              case CommandDirective.BuiltIn(_) => true
              case _                           => false
            },
            text.contains("<directory>"),
            text.contains(".xml"),
            text.contains(".xml.gz"),
            text.contains(".zip"),
            text.contains("dmarc-report.html"),
            text.contains("default browser")
          )
        }
      }
    },
    test("rejects a second directory before publishing or opening a report") {
      withDirectory { dir =>
        val target = dir.resolve("dmarc-report.html")
        for {
          _ <- write(target, oldHtml)
          _ <- write(dir.resolve(inputName), xml)
          extraDir <- ZIO.attemptBlockingIO(
            Files.createDirectory(dir.resolve("extra"))
          )
          opens <- Ref.make(0)
          app = CliApp.make(Main.Name, Main.Version, text(""), Main.atbp) {
            case (_, command: Dmarc) =>
              command.runWith(
                _ => opens.update(_ + 1),
                DmarcInputs.list,
                DmarcPublication.live
              )
            case (_, command) => command.execute
          }
          args = List("--quiet", "dmarc", dir.toString, extraDir.toString)
          exit <- app.run(args).exit
          diagnostics <- TestConsole.output
          contents <- ZIO.attemptBlockingIO(Files.readAllBytes(target))
          calls <- opens.get
        } yield assertTrue(
          exit.isFailure,
          diagnostics.exists(_.contains("Expected at most one directory")),
          contents.sameElements(oldHtml.getBytes(UTF_8)),
          calls == 0
        )
      }
    },
    test(
      "refreshes UTF-8 HTML and prints the path before opening its file URI"
    ) {
      withDirectory { dir =>
        val target = dir.resolve("dmarc-report.html")
        for {
          _ <- write(target, oldHtml)
          _ <- write(dir.resolve(inputName), xml)
          nested <- ZIO.attemptBlockingIO(
            Files.createDirectory(dir.resolve("nested"))
          )
          _ <- write(nested.resolve("another.xml"), xml)
          _ <- write(dir.resolve("unrelated.txt"), xml)
          _ <- ZIO.attemptBlockingIO(
            Files.createDirectory(dir.resolve("not-a-file.xml"))
          )
          opens <- Ref.make(Vector.empty[(URI, String, Vector[String])])
          opener = (uri: URI) =>
            for {
              output <- TestConsole.output
              content <- read(Path.of(uri))
              _ <- opens.update(_ :+ (uri, content, output.toVector))
            } yield ()
          _ <- runWith(dir, opener, DmarcPublication.live)
          first <- read(target)
          _ <- write(
            dir.resolve(inputName),
            xml.replace("<count>5", "<count>12")
          )
          _ <- runWith(dir, opener, DmarcPublication.live)
          second <- read(target)
          opened <- opens.get
        } yield assertTrue(
          first.contains("<th scope=\"row\">Observations</th><td>5</td>"),
          second.contains("<th scope=\"row\">Observations</th><td>12</td>"),
          first.contains("Fictional Réceiver"),
          opened.map(_._1) == Vector(target.toUri, target.toUri),
          opened.map(_._2) == Vector(first, second),
          opened.map(_._3) == Vector(
            Vector(s"$target\n"),
            Vector(s"$target\n", s"$target\n")
          )
        )
      }
    },
    test(
      "finishes after the Linux desktop handoff while the viewer remains open"
    ) {
      withDirectory { dir =>
        val target = dir.resolve("dmarc-report.html")
        ZIO.acquireReleaseWith(shell("exec sleep 30"))(viewer =>
          ZIO.succeed(viewer.destroyForcibly()).unit
        ) { viewer =>
          for {
            _ <- write(dir.resolve(inputName), xml)
            handedOff <- Ref.make(Vector.empty[(List[String], Vector[String])])
            opener = (uri: URI) =>
              DmarcPublication.openLinuxBrowser(
                uri,
                builder =>
                  builder.command().asScala.toList match {
                    case "xdg-settings" :: _ =>
                      shell("printf 'example.viewer.desktop\\n'")
                    case command @ ("gtk-launch" :: _) =>
                      TestConsole.output.flatMap(output =>
                        handedOff.update(_ :+ (command, output.toVector))
                      ) *> shell("exit 0")
                    case _ => ZIO.succeed(viewer)
                  }
              )
            completed <- Live.withLive(
              runWith(dir, opener, DmarcPublication.live)
            )(
              _.timeout(Duration.fromSeconds(3))
            )
            handoffs <- handedOff.get
            result <- read(target)
            alive <- ZIO.succeed(viewer.isAlive)
          } yield assertTrue(
            completed.nonEmpty,
            alive,
            handoffs == Vector(
              (
                List(
                  "gtk-launch",
                  "--",
                  "example.viewer.desktop",
                  target.toUri.toASCIIString
                ),
                Vector(s"$target\n")
              )
            ),
            result.trim.endsWith("</html>")
          )
        }
      }
    },
    test(
      "falls back to GIO when GTK is unavailable and returns after handoff"
    ) {
      withDirectory { dir =>
        val target = dir.resolve("dmarc-report.html")
        val desktop = dir.resolve("example.viewer.desktop")
        ZIO.acquireReleaseWith(shell("exec sleep 30"))(viewer =>
          ZIO.succeed(viewer.destroyForcibly()).unit
        ) { viewer =>
          for {
            _ <- write(dir.resolve(inputName), xml)
            calls <- Ref.make(Vector.empty[(List[String], Vector[String])])
            opener = (uri: URI) =>
              DmarcPublication.openLinuxBrowser(
                uri,
                builder =>
                  builder.command().asScala.toList match {
                    case "xdg-settings" :: _ =>
                      shell("printf 'example.viewer.desktop\\n'")
                    case "gtk-launch" :: _ =>
                      ZIO.attemptBlockingIO(
                        new ProcessBuilder(
                          dir.resolve("missing-gtk-launch").toString
                        ).start()
                      )
                    case command @ ("gio" :: _) =>
                      TestConsole.output.flatMap(output =>
                        calls.update(_ :+ (command, output.toVector))
                      ) *> shell("exit 0")
                    case _ => ZIO.fail(new IOException("unexpected launcher"))
                  },
                _ => ZIO.succeed(desktop)
              )
            completed <- Live.withLive(
              runWith(dir, opener, DmarcPublication.live)
            )(_.timeout(Duration.fromSeconds(3)))
            handoffs <- calls.get
            html <- read(target)
          } yield assertTrue(
            completed.nonEmpty,
            viewer.isAlive,
            handoffs == Vector(
              (
                List(
                  "gio",
                  "launch",
                  desktop.toString,
                  target.toUri.toASCIIString
                ),
                Vector(s"$target\n")
              )
            ),
            html.trim.endsWith("</html>")
          )
        }
      }
    },
    test(
      "resolves desktop IDs in XDG directory precedence including nested entries"
    ) {
      withDirectory { dir =>
        for {
          first <- ZIO.attemptBlockingIO(
            Files.createDirectory(dir.resolve("first"))
          )
          second <- ZIO.attemptBlockingIO(
            Files.createDirectory(dir.resolve("second"))
          )
          nested <- ZIO.attemptBlockingIO(
            Files.createDirectory(first.resolve("vendor"))
          )
          expected = nested.resolve("viewer.desktop")
          _ <- write(expected, "first")
          _ <- write(second.resolve("vendor-viewer.desktop"), "second")
          found <- ZIO.attemptBlockingIO(
            DmarcPublication.findDesktopFile(
              "vendor-viewer.desktop",
              Seq(first, second)
            )
          )
        } yield assertTrue(found.contains(expected))
      }
    },
    test("reports unavailable or rejected GIO handoffs without retrying") {
      withDirectory { dir =>
        val target = dir.resolve("dmarc-report.html")
        val desktop = dir.resolve("example.viewer.desktop")
        for {
          _ <- write(dir.resolve(inputName), xml)
          calls <- Ref.make(Vector.empty[String])
          run = (missing: Boolean) =>
            runAndCaptureExit(
              runWith(
                dir,
                uri =>
                  DmarcPublication.openLinuxBrowser(
                    uri,
                    builder => {
                      val executable = builder.command().getFirst
                      calls.update(_ :+ executable) *> (executable match {
                        case "xdg-settings" =>
                          shell("printf 'example.viewer.desktop\\n'")
                        case "gtk-launch" =>
                          ZIO.fail(
                            new java.nio.file.NoSuchFileException(executable)
                          )
                        case "gio" if missing =>
                          ZIO.fail(
                            new java.nio.file.NoSuchFileException(executable)
                          )
                        case "gio" => shell("exit 6")
                        case _     =>
                          ZIO.fail(new IOException("unexpected launcher"))
                      })
                    },
                    _ => ZIO.succeed(desktop)
                  ),
                DmarcPublication.live
              )
            )
          rejected <- run(false)
          missing <- run(true)
          commands <- calls.get
          output <- TestConsole.output
          html <- read(target)
        } yield assertTrue(
          rejected.exists(_.code != 0),
          missing.exists(_.code != 0),
          commands == Vector(
            "xdg-settings",
            "gtk-launch",
            "gio",
            "xdg-settings",
            "gtk-launch",
            "gio"
          ),
          output.toVector == Vector(s"$target\n", s"$target\n"),
          html.trim.endsWith("</html>")
        )
      }
    },
    test(
      "returns a nonzero exit after Linux desktop rejection and keeps the printed HTML"
    ) {
      withDirectory { dir =>
        val target = dir.resolve("dmarc-report.html")
        for {
          _ <- write(dir.resolve(inputName), xml)
          exit <- runAndCaptureExit(
            runWith(
              dir,
              uri =>
                DmarcPublication.openLinuxBrowser(
                  uri,
                  builder =>
                    if (builder.command().getFirst == "xdg-settings")
                      shell("printf 'example.viewer.desktop\\n'")
                    else shell("exit 6")
                ),
              DmarcPublication.live
            )
          )
          output <- TestConsole.output
          logs <- ZTestLogger.logOutput.map(_.map(_.message()))
          result <- read(target)
        } yield assertTrue(
          exit.exists(_.code != 0),
          output.toVector == Vector(s"$target\n"),
          logs.exists(_.contains("gtk-launch exited with status 6")),
          result.contains("Fictional Réceiver")
        )
      }
    },
    test(
      "diagnoses invalid directories, unreadable directories, and zero usable reports"
    ) {
      withDirectory { dir =>
        val target = dir.resolve("dmarc-report.html")
        for {
          _ <- write(target, oldHtml)
          _ <- write(dir.resolve(inputName), "<invalid>")
          opens <- Ref.make(0)
          opener = (_: URI) => opens.update(_ + 1)
          missing <- runAndCaptureExit(
            runWith(dir.resolve("missing"), opener, DmarcPublication.live)
          )
          unreadable <- runAndCaptureExit(
            Dmarc(dir).runWith(
              opener,
              _ => ZIO.fail(new IOException("synthetic unreadable directory")),
              DmarcPublication.live
            )
          )
          zero <- runAndCaptureExit(runWith(dir, opener, DmarcPublication.live))
          logs <- ZTestLogger.logOutput
          result <- read(target)
          calls <- opens.get
          output <- TestConsole.output
        } yield assertTrue(
          List(missing, unreadable, zero).forall(_.exists(_.code != 0)),
          logs.exists(_.message().contains("missing")),
          logs.exists(_.message().contains("synthetic unreadable directory")),
          logs.exists(_.message().contains("no usable")),
          result == oldHtml,
          output.isEmpty,
          calls == 0
        )
      }
    },
    test(
      "rejects metadata-only feedback before replacing or opening a report"
    ) {
      withDirectory { dir =>
        val target = dir.resolve("dmarc-report.html")
        val source = "metadata-only.xml"
        for {
          _ <- write(target, oldHtml)
          _ <- write(
            dir.resolve(source),
            xml.replaceFirst("(?s)<record>.*?</record>", "")
          )
          opens <- Ref.make(0)
          exit <- runAndCaptureExit(
            runWith(dir, _ => opens.update(_ + 1), DmarcPublication.live)
          )
          logs <- ZTestLogger.logOutput
          contents <- ZIO.attemptBlockingIO(Files.readAllBytes(target))
          calls <- opens.get
          output <- TestConsole.output
        } yield assertTrue(
          exit.exists(_.code != 0),
          logs.exists(
            _.message().contains(s"$source: missing feedback/record")
          ),
          contents.sameElements(oldHtml.getBytes(UTF_8)),
          calls == 0,
          output.isEmpty
        )
      }
    },
    test("rejects a missing directory component before a parent reference") {
      withDirectory { dir =>
        val target = dir.resolve("dmarc-report.html")
        val requested = dir.resolve("missing").resolve("..")
        for {
          _ <- write(target, oldHtml)
          _ <- write(dir.resolve(inputName), xml)
          command <- parse(requested.toString)
          opens <- Ref.make(0)
          exit <- runAndCaptureExit(
            command.runWith(
              _ => opens.update(_ + 1),
              DmarcInputs.list,
              DmarcPublication.live
            )
          )
          logs <- ZTestLogger.logOutput
          contents <- ZIO.attemptBlockingIO(Files.readAllBytes(target))
          calls <- opens.get
          output <- TestConsole.output
        } yield assertTrue(
          exit.exists(_.code != 0),
          logs.exists(_.message().contains(requested.toString)),
          contents.sameElements(oldHtml.getBytes(UTF_8)),
          calls == 0,
          output.isEmpty
        )
      }
    },
    test("uses the filesystem parent of a symlink target") {
      withDirectory { dir =>
        val lexicalOutput = dir.resolve("dmarc-report.html")
        for {
          _ <- write(lexicalOutput, oldHtml)
          _ <- write(dir.resolve(inputName), xml)
          parent <- ZIO.attemptBlockingIO(
            Files.createDirectory(dir.resolve("target parent"))
          )
          child <- ZIO.attemptBlockingIO(
            Files.createDirectory(parent.resolve("target child"))
          )
          link <- ZIO.attemptBlockingIO(
            Files.createSymbolicLink(dir.resolve("link"), child)
          )
          target = parent.resolve("dmarc-report.html")
          _ <- write(target, oldHtml)
          _ <- write(
            parent.resolve(inputName),
            xml.replace("<count>5", "<count>12")
          )
          command <- parse(link.resolve("..").toString)
          opens <- Ref.make(Vector.empty[URI])
          _ <- command.runWith(
            uri => opens.update(_ :+ uri),
            DmarcInputs.list,
            DmarcPublication.live
          )
          contents <- read(target)
          lexicalContents <- read(lexicalOutput)
          opened <- opens.get
          output <- TestConsole.output
        } yield assertTrue(
          contents.contains("<th scope=\"row\">Observations</th><td>12</td>"),
          lexicalContents == oldHtml,
          opened == Vector(target.toUri),
          output.toVector == Vector(s"$target\n")
        )
      }
    },
    test("a failed write keeps the old HTML and removes the temporary file") {
      withDirectory { dir =>
        val operations = DmarcPublication.live.copy(write =
          (temp, _) =>
            write(temp, "incomplete") *> ZIO.fail(
              new IOException("synthetic write failure")
            )
        )
        publicationFailure(dir, operations, "synthetic write failure")
      }
    },
    test("failed atomic replacement leaves the old HTML byte-for-byte intact") {
      withDirectory { dir =>
        for {
          completed <- Ref.make(Option.empty[String])
          operations = DmarcPublication.live.copy(move =
            (temp, _) =>
              read(temp).flatMap(contents => completed.set(Some(contents))) *>
                ZIO.fail(
                  new IOException("synthetic atomic replacement failure")
                )
          )
          verified <- publicationFailure(
            dir,
            operations,
            "synthetic atomic replacement failure"
          )
          staged <- completed.get
        } yield verified && assertTrue(
          staged.exists(_.contains("Fictional Réceiver")),
          staged.exists(_.trim.endsWith("</html>"))
        )
      }
    }
  )

  private def publicationFailure(
      dir: Path,
      operations: DmarcPublication.Operations,
      reason: String
  ): Task[TestResult] = {
    val target = dir.resolve("dmarc-report.html")
    for {
      _ <- write(target, oldHtml)
      _ <- write(dir.resolve(inputName), xml)
      opens <- Ref.make(0)
      exit <- runAndCaptureExit(
        runWith(dir, _ => opens.update(_ + 1), operations)
      )
      logs <- ZTestLogger.logOutput
      contents <- ZIO.attemptBlockingIO(Files.readAllBytes(target))
      names <- directoryEntries(dir)
      calls <- opens.get
      output <- TestConsole.output
    } yield assertTrue(
      exit.exists(_.code != 0),
      logs.exists(_.message().contains(reason)),
      contents.sameElements(oldHtml.getBytes(UTF_8)),
      names == Set(inputName, "dmarc-report.html"),
      calls == 0,
      output.isEmpty
    )
  }
}
