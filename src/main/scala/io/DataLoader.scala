package io
import scala.io.Source
import validation.LeagueError
import scala.util.{Try, Using}
import model._
import core.League
import java.nio.file.{Path, Paths}

object DataLoader {
  def readLines(path: String): Try[List[String]] =
    Using(Source.fromFile(path, "UTF-8")) {
      source => source.getLines().toList
    }

  def collectResults[A](results: List[Either[LeagueError, A]]): LoadResult[A] =
    val validRecords = results.collect{
      case Right(record) => record
    }
    val errors = results.collect{
      case Left(error) => error
    }

    LoadResult(validRecords, errors)

  def loadFile[A](path: String, parser: String => Either[LeagueError, A]): Either[LeagueError, LoadResult[A]] =
    for {
      lines <- readLines(path).toEither.left.map(e => LeagueError.FileReadError(path, e.getMessage))
      results = lines.map(parser)
    }yield collectResults(results)

  def loadPlayers(dataDirectory: Path = Paths.get("data")): Either[LeagueError, LoadResult[Player]] =
    loadFile(dataDirectory.resolve("players.csv").toString, CsvParser.parsePlayer)

  def loadTeams(dataDirectory: Path = Paths.get("data")): Either[LeagueError, LoadResult[Team]] =
    loadFile(dataDirectory.resolve("teams.csv").toString, CsvParser.parseTeam)

  def loadFixtures(dataDirectory: Path = Paths.get("data")): Either[LeagueError, LoadResult[Fixture]] =
    loadFile(dataDirectory.resolve("fixtures.csv").toString, CsvParser.parseFixture)

  def loadResults(dataDirectory: Path = Paths.get("data")): Either[LeagueError, LoadResult[Result]] =
    loadFile(dataDirectory.resolve("results.csv").toString, CsvParser.parseResult)

  def loadUsers(dataDirectory: Path = Paths.get("data")): Either[LeagueError, LoadResult[User]] =
    loadFile(dataDirectory.resolve("staff.csv").toString, CsvParser.parseUser)

  def loadEvents(dataDirectory: Path = Paths.get("data")): Either[LeagueError, LoadResult[MatchEvent]] =
    loadFile(dataDirectory.resolve("events.csv").toString, CsvParser.parseMatchEvent)

  def loadLeague(dataDirectory: Path = Paths.get("data")): Either[LeagueError, LeagueLoadResult] =
    for{
      playersResult <- loadPlayers(dataDirectory)
      teamsResult <- loadTeams(dataDirectory)
      fixturesResult <- loadFixtures(dataDirectory)
      resultsResult <- loadResults(dataDirectory)
      usersResult <- loadUsers(dataDirectory)
      eventResult <- loadEvents(dataDirectory)
      league <- League.fromRecords(playersResult.validRecords, teamsResult.validRecords, fixturesResult.validRecords, usersResult.validRecords, resultsResult.validRecords, eventResult.validRecords)
      errors = playersResult.errors ++ teamsResult.errors ++ fixturesResult.errors ++ resultsResult.errors ++ usersResult.errors ++ eventResult.errors
    }yield LeagueLoadResult(league, errors)


}
