package model

import validation.{LeagueError, Validation}

case class Team(id: TeamId, name: String, homeGround: String, foundedYear: Int)

object Team:
  def create(id: TeamId, name: String, homeGround: String, foundedYear: Int): Either[LeagueError, Team] =
    for
      _ <- Validation.teamId(id)
      _ <- Validation.text(name, "Team name")
      _ <- Validation.text(homeGround, "Home ground")
      _ <- Validation.input(foundedYear >= 1 && foundedYear <= 9999, "Invalid founded year")
    yield Team(id, name.trim, homeGround.trim, foundedYear)
