package model
import validation.LeagueError.InvalidScore

import java.time.LocalDateTime
import validation.{LeagueError, Validation}

case class Result private (id: FixtureId, homeGoals: Int, awayGoals: Int, recordedBy: UserId, time: LocalDateTime)

object Result:
  private def validScore(homeGoals: Int, awayGoals: Int): Either[LeagueError, Unit] =
    if homeGoals >= 0 && awayGoals >= 0 then Right(())
    else Left(InvalidScore(homeGoals, awayGoals))


  def create(id: FixtureId, homeGoals: Int, awayGoals: Int, recordedBy: UserId, time: LocalDateTime): Either[LeagueError, Result] =
    validScore(homeGoals, awayGoals).map(
      _ => new Result(id, homeGoals, awayGoals, recordedBy, time)
    )
