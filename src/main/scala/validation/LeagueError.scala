package validation

import model._

enum LeagueError:
  case InvalidInput(message: String)
  case PermissionDenied(message: String)
  case InvalidOperation(message: String)
  case FileWriteError(path: String, message: String)
  case ScoreMismatch(fixtureId: FixtureId)
  case DuplicateShirtNumber(teamId: TeamId, number: Int)
  case SquadFull(teamId: TeamId)
  // entity
  case InvalidPlayerNumber(number: Int)
  case InvalidMinute(minute: Int)
  case SameTeam(teamId: TeamId)
  case InvalidRound(round: Int)
  case InvalidScore(homeGoals: Int, awayGoals: Int)
  case InvalidRoleTeam(role: Role, teamId: Option[TeamId])
  
  //data
  case InvalidInt(text: String)
  case InvalidDate(date: String)
  case InvalidDateTime(dateTime: String)
  case InvalidRole(role: String)
  case InvalidPosition(position: String)
  case InvalidFixtureStatus(text: String)
  case InvalidEvent(text: String)
  case InvalidFieldCount(expected: Int, actual: Int)
  case FileReadError(path: String, message: String)

  // core
  case DuplicateId(entityName: String)
  case UnknownId(entityName: String)
  case InvalidReference(entityName: String, referenceName: String)
  
  case  InvalidRefereeRole	(fixtureId: FixtureId)	
  case  InconsistentFixtureStatus	(fixtureId: FixtureId)	
  case  InconsistentResultReferee	(fixtureId: FixtureId)	
  case  InconsistentMatchEvent	(fixtureId: FixtureId)	