package model
import validation.LeagueError.InvalidRoleTeam
import validation.{LeagueError, Validation}
case class User private(id: UserId, name: String, role: Role, team: Option[TeamId], passwordHash: String)

object User:
  private def validRoleTeam(role: Role, teamId: Option[TeamId]): Either[LeagueError, Unit] =
    val valid = role match
      case Role.Manager => teamId.isDefined
      case Role.Referee | Role.Admin => teamId.isEmpty
    Either.cond(
      valid,
      (),
      InvalidRoleTeam(role, teamId)
    )
  
  def create(id: UserId, name: String, role: Role, team: Option[TeamId], passwordHash: String): Either[validation.LeagueError, User] =
    for
      _ <- Validation.userId(id)
      _ <- Validation.name(name)
      _ <- Validation.required(role, "Role")
      _ <- Validation.required(team, "Optional team")
      _ <- Validation.all(team)(Validation.teamId)
      _ <- validRoleTeam(role, team)
      _ <- Validation.text(passwordHash, "Password hash", allowCommas = true)
    yield new User(id, name.trim, role, team, passwordHash)
