package model

import java.time.LocalDate
import validation.LeagueError
import validation.LeagueError.InvalidPlayerNumber
import validation.Validation

case class Player private (playerId: PlayerId, teamId: TeamId, name: String, dateOfBirth: LocalDate,  position: Position, shirtNumber: Int)

object Player:
  private def validShirtNumber(shirtNumber: Int): Either[LeagueError, Unit] =
    if shirtNumber >= 1 && shirtNumber <= 99 then
      Right(())
    else
      Left(InvalidPlayerNumber(shirtNumber))


  def create(
              playerId: PlayerId, teamId: TeamId, name: String, dateOfBirth: LocalDate,  position: Position, shirtNumber: Int
            ): Either[LeagueError, Player] =
    for
      _ <- Validation.playerId(playerId)
      _ <- Validation.teamId(teamId)
      _ <- Validation.name(name)
      _ <- Validation.date(dateOfBirth)
      _ <- Validation.required(position, "Position")
      _ <- validShirtNumber(shirtNumber)
    yield new Player(playerId, teamId, name.trim, dateOfBirth, position, shirtNumber)
