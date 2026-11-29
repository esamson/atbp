package ph.samson.atbp.cli

import zio.Cause
import zio.Console
import zio.ExitCode
import zio.Runtime
import zio.UIO
import zio.ZIO
import zio.ZIOAppArgs
import zio.ZLayer
import zio.cli.CliApp
import zio.cli.CliConfig
import zio.cli.Command
import zio.cli.CommandDirective
import zio.cli.HelpDoc.*
import zio.cli.HelpDoc.Span.*
import zio.cli.Options
import zio.cli.ZIOCliDefault
import zio.config.typesafe.TypesafeConfigProvider
import zio.logging.consoleErrLogger

object Main extends ZIOCliDefault {

  val Name = "atbp"

  val Version = {
    // read version info from JAR manifest
    val pak = Main.getClass.getPackage
    Option(pak.getImplementationVersion) match {
      case Some(version) => s"v$version"
      case None          =>
        // we're running unpackaged
        "(dev)"
    }
  }

  val verbose = Options.boolean("verbose").alias("v") ?? "Print out debug logs."
  val quiet = Options.boolean("quiet").alias("q") ??
    "Only print warning logs. Takes precedence over verbose flag."
  val logging = verbose ++ quiet

  val atbp = Command(Name, logging)
    .subcommands(
      Dmarc.command,
      Hubad.command,
      Liga.command,
      Markdown2Confluence.command,
      MarkdownMerge.command,
      Plate.command,
      Retext.command,
      Stmt2Csv.command,
      TraceViz.command
    )
    .withHelp(
      blocks(
        p(
          "Unrelated tools that I'm too lazy to build and package and install" +
            " separately. Each tool is its own command. See list below."
        ),
        p(
          spans(
            text("Use "),
            code("atbp <command> --help"),
            text(" for specific help for each tool.")
          )
        ),
        h2("Configuration"),
        p(
          spans(
            text("User configuration is read from "),
            code(Conf.Resolver.get("application.conf").pathAsString),
            text(" as a HOCON formatted file.")
          )
        )
      )
    )

  override def run =
    ZIOAppArgs.getArgs.flatMap(args =>
      runWithDmarcArgumentCheck(args.toList, super.run, exit(_))
    )

  private[cli] def runWithDmarcArgumentCheck[R, E](
      args: List[String],
      run: ZIO[R, E, Any],
      requestExit: ExitCode => UIO[Unit]
  ): ZIO[R, E, Any] =
    // CliApp dispatches the command without checking the parser's leftovers.
    atbp.parse(Name :: args, CliConfig.default).either.flatMap {
      case Right(CommandDirective.UserDefined(_ :: _, (_, _: Dmarc))) =>
        Console.printLineError(Dmarc.extraArgumentUsage).ignore *>
          requestExit(ExitCode.failure)
      case _ => run
    }

  override def cliApp = CliApp.make(
    name = Name,
    version = Version,
    summary = text("Assorted tooling bits and pieces"),
    command = atbp
  ) { case ((verbose, quiet), toolCommand) =>
    val run = toolCommand.execute.tapErrorCause { cause =>
      ZIO.logErrorCause(s"run failed: $toolCommand", cause)
    }

    val logger = if (quiet) {
      quietLogger
    } else if (verbose) {
      verboseLogger
    } else {
      regularLogger
    }

    handleRunFailure(run, exit(_)).provide(logger)
  }

  private[cli] def handleRunFailure(
      run: ZIO[Any, Throwable, Unit],
      requestExit: ExitCode => ZIO[Any, Nothing, Unit]
  ): ZIO[Any, Throwable, Unit] =
    run.catchSomeCause { case f @ Cause.Fail(throwable, _) =>
      throwable match {
        case _: IllegalArgumentException =>
          logAndExit(f, ExitCode(1), requestExit)
        case _ =>
          for {
            _ <- ZIO.logErrorCause(s"Unhandled $throwable", f)
            u <- logAndExit(f, ExitCode(11), requestExit)
          } yield u
      }
    }

  private def logAndExit(
      cause: Cause.Fail[Throwable],
      exitCode: ExitCode,
      requestExit: ExitCode => ZIO[Any, Nothing, Unit]
  ): ZIO[Any, Nothing, Unit] =
    for {
      _ <- ZIO.logDebugCause(cause)
      _ <- ZIO.logError(cause.value.getMessage)
      _ <- requestExit(exitCode)
    } yield ()

  lazy val quietLogger = {
    val configProvider = TypesafeConfigProvider.fromHoconString(
      """logger {
        |  format = "%message%cause"
        |  filter {
        |    rootLevel = WARN
        |  }
        |}
        |""".stripMargin
    )
    Runtime.removeDefaultLoggers
      >>> Runtime.setConfigProvider(configProvider)
      >>> consoleErrLogger()
  }

  lazy val regularLogger = {
    val configProvider = TypesafeConfigProvider.fromHoconString(
      """logger {
        |  format = "%message%cause"
        |  filter {
        |    rootLevel = INFO
        |  }
        |}
        |""".stripMargin
    )
    Runtime.removeDefaultLoggers
      >>> Runtime.setConfigProvider(configProvider)
      >>> consoleErrLogger()
  }

  lazy val verboseLogger = {
    val configProvider = TypesafeConfigProvider.fromHoconString(
      """logger {
        |  format = "[%level %name][%spans][%kvs] %message%cause"
        |  filter {
        |    rootLevel = DEBUG
        |  }
        |}
        |""".stripMargin
    )
    Runtime.removeDefaultLoggers
      >>> Runtime.setConfigProvider(configProvider)
      >>> consoleErrLogger()
  }
}
