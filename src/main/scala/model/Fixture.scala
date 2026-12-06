package model

import java.time.LocalDateTime
import validation.{LeagueError, Validation}
import validation.LeagueError.{InvalidRound, SameTeam}

case class Fixture private (id: FixtureId, round: Int, kickOff: LocalDateTime, homeTeamId: TeamId, awayTeamId:TeamId, refereeId: UserId, status: FixtureStatus)
object Fixture:
  private def validRound(round: Int): Either[LeagueError, Unit] =
    if round >= 1 && round <= 18 then Right(())
    else Left(InvalidRound(round))

  private def validDifferentTeams(homeTeamId: TeamId, awayTeamId: TeamId): Either[LeagueError, Unit] =
    if homeTeamId == awayTeamId then Left(SameTeam(homeTeamId))
    else Right(())
    
  def create(id: FixtureId, round: Int, kickOff: LocalDateTime, homeTeamId: TeamId, awayTeamId:TeamId, refereeId: UserId, status: FixtureStatus):Either[LeagueError, Fixture] =
    for
      _ <- Validation.fixtureId(id)
      _ <- Validation.teamId(homeTeamId)
      _ <- Validation.teamId(awayTeamId)
      _ <- Validation.userId(refereeId)
      _ <- Validation.dateTime(kickOff)
      _ <- Validation.required(status, "Fixture status")
      _ <- validRound(round)
      _ <- validDifferentTeams(homeTeamId, awayTeamId)
    yield new Fixture(id, round, kickOff, homeTeamId, awayTeamId, refereeId, status)
        
