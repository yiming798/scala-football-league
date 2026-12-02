package io
import validation.LeagueError

import java.time.{LocalDate, LocalDateTime}
import scala.util.Try
import model.Role
import validation.LeagueError.InvalidFixtureStatus
import model.TeamId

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
    Try(Role.valueOf(role)).toOption.toRight(LeagueError.InvalidRole(role))

  def parsePosition(position: String): Either[LeagueError, model.Position] =
    Try(model.Position.valueOf(position)).toOption.toRight(LeagueError.InvalidPosition(position))

  def parseFixtureStatus(status: String): Either[LeagueError, model.FixtureStatus] =
    Try(model.FixtureStatus.valueOf(status)).toOption.toRight(InvalidFixtureStatus(status))

  def parseEventType(eventType: String): Either[LeagueError, model.EventType] =
    Try(model.EventType.valueOf(eventType)).toOption.toRight(LeagueError.InvalidEvent(eventType))

  def parseOptionalTeamId(teamId: String): Option[TeamId] =
    Option.when(teamId.nonEmpty)(model.TeamId(teamId))





}
