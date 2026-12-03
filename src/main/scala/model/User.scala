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
    validRoleTeam(role, team).map(
      _ => new User(id, name, role, team, passwordHash)
      
    )
