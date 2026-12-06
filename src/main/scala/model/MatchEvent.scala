package model

import validation.LeagueError.InvalidMinute
import validation.{LeagueError, Validation}

case class MatchEvent private (id: FixtureId,minute: Int, teamId: TeamId, playerId: PlayerId, eventType: EventType)

object MatchEvent:
  private def validMinute(minute: Int): Either[LeagueError, Unit] =
    if minute >= 1 && minute <= 90 then Right(())
    else Left(InvalidMinute(minute))


  def create(id: FixtureId,minute: Int, teamId: TeamId, playerId: PlayerId, eventType: EventType): Either[LeagueError, MatchEvent] =
    for
      _ <- Validation.fixtureId(id)
      _ <- Validation.teamId(teamId)
      _ <- Validation.playerId(playerId)
      _ <- Validation.required(eventType, "Event type")
      _ <- validMinute(minute)
    yield new MatchEvent(id, minute, teamId, playerId, eventType)
    