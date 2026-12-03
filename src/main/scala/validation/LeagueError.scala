package validation

import model.TeamId
import model.Role

enum LeagueError:
  case InvalidPlayerNumber(number: Int)
  case InvalidMinute(minute: Int)
  case SameTeam(teamId: TeamId)
  case InvalidRound(round: Int)
  case InvalidScore(homeGoals: Int, awayGoals: Int)
  case InvalidRoleTeam(role: Role, teamId: Option[TeamId])
  
  
  case InvalidInt(text: String)
  case InvalidDate(date: String)
  case InvalidDateTime(dateTime: String)
  case InvalidRole(role: String)
  case InvalidPosition(position: String)
  case InvalidFixtureStatus(text: String)
  case InvalidEvent(text: String)
  case InvalidFieldCount(expected: Int, actual: Int)
  case FileReadError(path: String, message: String)

