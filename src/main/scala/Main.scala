import app.Application
import cli.ConsoleApp
import java.nio.file.{Path, Paths}
import validation.ErrorMessages
import web.LeagueServer
import scala.util.Try

object Main:
  private case class Options(web: Boolean = false, check: Boolean = false,
                             port: Int = 8080, data: Path = Paths.get("data"),
                             archive: Option[Path] = None)

  def main(args: Array[String]): Unit =
    if args.contains("--help") then usage()
    else parse(args.toList, Options()) match
      case Left(error) => abort(error)
      case Right(options) =>
        val data = options.data.toAbsolutePath.normalize()
        val archive = options.archive.getOrElse(Option(data.getParent).getOrElse(data).resolve("archive"))
        Application.open(data, archive) match
          case Left(error) => abort(ErrorMessages.text(error))
          case Right(application) =>
            if options.check then printSummary(application)
            else if options.web then startWeb(application, options.port)
            else ConsoleApp.run(application)

  private def parse(args: List[String], options: Options): Either[String, Options] = args match
    case Nil => Right(options)
    case "--cli" :: rest => parse(rest, options.copy(web = false))
    case "--web" :: rest => parse(rest, options.copy(web = true))
    case "--check" :: rest => parse(rest, options.copy(check = true))
    case "--data" :: value :: rest =>
      parsePath(value).flatMap(path => parse(rest, options.copy(data = path)))
    case "--archive" :: value :: rest =>
      parsePath(value).flatMap(path => parse(rest, options.copy(archive = Some(path))))
    case "--port" :: value :: rest =>
      value.toIntOption.filter(port => port >= 1024 && port <= 65535)
        .toRight("Port must be between 1024 and 65535.")
        .flatMap(port => parse(rest, options.copy(port = port)))
    case option :: _ => Left(s"Unknown or incomplete option: $option. Use --help.")

  private def parsePath(value: String): Either[String, Path] =
    Try(Paths.get(value)).toEither.left.map(_ => "Enter a valid directory path.")

  private def startWeb(application: Application, port: Int): Unit =
    LeagueServer.start(application, port) match
      case Left(error) => abort(error)
      case Right(server) =>
        Runtime.getRuntime.addShutdownHook(new Thread(() => server.stop()))
        println(s"Riverside League is running at http://127.0.0.1:${server.port}")
        println("Use Ctrl+C to stop. Every successful change is saved immediately.")
        server.awaitTermination()

  private def printSummary(application: Application): Unit =
    val league = application.snapshot
    println(s"Loaded ${league.teams.size} teams, ${league.players.size} players, " +
      s"${league.users.size} users, ${league.fixtures.size} fixtures, " +
      s"${league.results.size} results and ${league.allEvents.size} goal events.")
    println("All records passed validation. No data was changed.")

  private def usage(): Unit =
    println("Riverside Amateur Football League")
    println("sbt \"run --cli\"                  Start the command-line application")
    println("sbt \"run --web\"                  Start the local browser application")
    println("sbt \"run --check\"                Validate data without changing files")
    println("Options: --data <directory> --archive <directory> --port <1024-65535>")

  private def abort(message: String): Unit =
    System.err.println(message)
    System.exit(1)
