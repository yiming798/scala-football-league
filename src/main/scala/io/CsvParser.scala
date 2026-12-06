package io
import validation.LeagueError

import java.time.{LocalDate, LocalDateTime}
import scala.util.Try
import model._
import validation.LeagueError.InvalidFixtureStatus

object CsvParser {
  def splitLine(line: String): Array[String] =
    line.split(",", -1)

  def splitStaffLine(line: String): Array[String] =
    line.split(",", 5)

  def parseInt(text: String): Either[LeagueError, Int] =
    text.toIntOption.toRight(LeagueError.InvalidInt(text))

  def parseDate(date: String): Either[LeagueError, java.time.LocalDate] =
    Try(LocalDate.parse(date)).toOption.toRight(LeagueError.InvalidDate(date))

  def parseDateTime(dateTime: String): Either[LeagueError, java.time.LocalDateTime] =
    Try(LocalDateTime.parse(dateTime)).toOption.toRight(LeagueError.InvalidDateTime(dateTime))

  def parseRole(role: String): Either[LeagueError, model.Role] =
    role match
      case "Administrator" | "Admin" => Right(Role.Admin)
      case "TeamManager" | "Manager" => Right(Role.Manager)
      case "Referee" => Right(Role.Referee)
      case _ => Left(LeagueError.InvalidRole(role))

  def parsePosition(position: String): Either[LeagueError, model.Position] =
    Try(model.Position.valueOf(position)).toOption.toRight(LeagueError.InvalidPosition(position))

  def parseFixtureStatus(status: String): Either[LeagueError, model.FixtureStatus] =
    Try(model.FixtureStatus.valueOf(status)).toOption.toRight(InvalidFixtureStatus(status))

  def parseEventType(eventType: String): Either[LeagueError, model.EventType] =
    Try(model.EventType.valueOf(eventType)).toOption.toRight(LeagueError.InvalidEvent(eventType))

  def parseOptionalTeamId(teamId: String): Option[TeamId] =
    Option.when(teamId.nonEmpty)(model.TeamId(teamId))

  def validFieldCount(fields: Array[String], expected: Int): Either[LeagueError,Unit] =
    if fields.length == expected then Right(())
    else Left(LeagueError.InvalidFieldCount(expected, fields.length))

  private def requiredFields(fields: String*): Either[LeagueError, Unit] =
    Either.cond(
      fields.forall(field => !field.isBlank && !field.exists(c => c == '\r' || c == '\n' || c == '\u0000')),
      (),
      LeagueError.InvalidInput("Required CSV fields must not be blank or contain line breaks/control characters")
    )

  def parseTeam(line: String): Either[LeagueError, Team] =
    val fields = splitLine(line)

    for{
      _ <- validFieldCount(fields, 4)
      _ <- requiredFields(fields*)
      id = TeamId(fields(0))
      name = fields(1)
      homeGround = fields(2)
      founded <- parseInt(fields(3))
      team <- Team.create(id, name, homeGround, founded)
    }yield team

  def parsePlayer(line: String): Either[LeagueError, Player] =
    val fields = splitLine(line)

    for{
      _ <- validFieldCount(fields, 6)
      _ <- requiredFields(fields*)
      playerId = PlayerId(fields(0))
      teamId = TeamId(fields(1))
      name = fields(2)
      dateOfBirth <- parseDate(fields(3))
      position <- parsePosition(fields(4))
      shirtNumber <- parseInt(fields(5))
      player <- Player.create(playerId, teamId, name, dateOfBirth, position,shirtNumber)
    }yield player

  def parseFixture(line: String): Either[LeagueError, Fixture] =
    val fields = splitLine(line)

    for{
      _ <- validFieldCount(fields, 7)
      _ <- requiredFields(fields*)
      fixtureId = FixtureId(fields(0))
      round <- parseInt(fields(1))
      kickOff <- parseDateTime(fields(2))
      homeTeamId = TeamId(fields(3))
      awayTeamId = TeamId(fields(4))
      refereeId = UserId(fields(5))
      fixtureStatus <- parseFixtureStatus(fields(6))
      fixture <- Fixture.create(fixtureId, round, kickOff, homeTeamId, awayTeamId, refereeId, fixtureStatus)
    }yield fixture

  def parseUser(line: String): Either[LeagueError, User] =
    val fields = splitStaffLine(line)

    for{
      _ <- validFieldCount(fields, 5)
      _ <- requiredFields(fields(0), fields(1), fields(2), fields(4))
      _ <- if fields(3).isEmpty then Right(()) else requiredFields(fields(3))
      userId = UserId(fields(0))
      name = fields(1)
      role <- parseRole(fields(2))
      teamId = parseOptionalTeamId(fields(3))
      passwordHash = fields(4)
      user <- User.create(userId, name, role, teamId, passwordHash)
    }yield user

  def parseMatchEvent(line: String): Either[LeagueError, MatchEvent] =
    val fields = splitLine(line)

    for{
      _ <- validFieldCount(fields, 5)
      _ <- requiredFields(fields*)
      fixtureId = FixtureId(fields(0))
      time <- parseInt(fields(1))
      teamId = TeamId(fields(2))
      playerId = PlayerId(fields(3))
      eventType <- parseEventType(fields(4))
      matchEvent <- MatchEvent.create(fixtureId, time, teamId, playerId, eventType)
    }yield matchEvent

  def parseResult(line: String): Either[LeagueError, Result] =
    val fields = splitLine(line)
    
    for{
      _ <- validFieldCount(fields, 5)
      _ <- requiredFields(fields*)
      fixtureId = FixtureId(fields(0))
      homeGoals <- parseInt(fields(1))
      awayGoals <- parseInt(fields(2))
      recordedBy = UserId(fields(3))
      time <- parseDateTime(fields(4))
      result <- Result.create(fixtureId, homeGoals, awayGoals, recordedBy, time)
    }yield result
    
    

}
