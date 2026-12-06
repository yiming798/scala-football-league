package app

import auth.Authenticator
import core.League
import io.{DataLoader, DataWriter}
import java.nio.file.Path
import java.time.{Clock, LocalDate, LocalDateTime}
import model.*
import validation.{ErrorMessages, LeagueError}

final class Application private (
    initial: League,
    val dataDirectory: Path,
    val archiveRoot: Path,
    val clock: Clock
):
  private var current = initial

  def snapshot: League = synchronized(current)

  def now: LocalDateTime = LocalDateTime.now(clock)

  def authenticate(id: String, password: String): Either[LeagueError, User] =
    Authenticator.verify(UserId(id.trim), password, snapshot)

  def register(actorId: UserId, teamId: TeamId, name: String, dateOfBirth: LocalDate,
               position: Position, shirtNumber: Int): Either[LeagueError, Unit] = synchronized {
    commit(current.registerPlayer(actorId, teamId, name, dateOfBirth, position,
      shirtNumber, LocalDate.now(clock)))
  }

  def record(actorId: UserId, fixtureId: FixtureId, homeGoals: Int, awayGoals: Int,
             matchEvents: List[MatchEvent]): Either[LeagueError, Unit] = synchronized {
    commit(current.recordResult(actorId, fixtureId, homeGoals, awayGoals, matchEvents, now))
  }

  def newSeason(actorId: UserId, firstSaturday: LocalDate,
                seasonName: String): Either[LeagueError, Path] = synchronized {
    for
      next <- current.startNewSeason(actorId, firstSaturday)
      archived <- DataWriter.saveNewSeason(next, dataDirectory, archiveRoot, seasonName)
    yield
      current = next
      archived
  }

  def seasonName: String =
    val dates = snapshot.fixtures.values.map(_.kickOff.toLocalDate).toList
    val year = dates.minOption.getOrElse(LocalDate.now(clock)).getYear
    f"$year%04d-${(year + 1) % 100}%02d"

  private def commit(next: Either[LeagueError, League]): Either[LeagueError, Unit] =
    next.flatMap(candidate => DataWriter.saveLeague(candidate, dataDirectory).map { _ =>
      current = candidate
    })

object Application:
  def open(dataDirectory: Path, archiveRoot: Path,
           clock: Clock = Clock.systemDefaultZone()): Either[LeagueError, Application] =
    DataLoader.loadLeague(dataDirectory).flatMap { loaded =>
      if loaded.errors.nonEmpty then
        val details = loaded.errors.map(ErrorMessages.text).mkString("; ")
        Left(LeagueError.InvalidOperation(
          s"Loading failed for ${loaded.errors.size} record(s). No files were changed. $details"))
      else Right(new Application(loaded.league, dataDirectory, archiveRoot, clock))
    }
