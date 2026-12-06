package validation

object ErrorMessages:
  def text(error: LeagueError): String = error match
    case LeagueError.InvalidInput(message) => message
    case LeagueError.PermissionDenied(message) => message
    case LeagueError.InvalidOperation(message) => message
    case LeagueError.FileWriteError(path, message) => s"Could not save $path: $message"
    case LeagueError.FileReadError(path, message) => s"Could not read $path: $message"
    case LeagueError.InvalidPlayerNumber(_) => "Shirt number must be between 1 and 99."
    case LeagueError.InvalidMinute(_) => "Event minute must be between 1 and 90."
    case LeagueError.SameTeam(_) => "Home and away teams must be different."
    case LeagueError.InvalidRound(_) => "Round must be between 1 and 18."
    case LeagueError.InvalidScore(_, _) => "Both scores must be non-negative integers."
    case LeagueError.InvalidRoleTeam(_, _) => "Only managers must be assigned a team."
    case LeagueError.InvalidInt(_) => "Enter a whole number."
    case LeagueError.InvalidDate(_) => "Enter a valid date in yyyy-MM-dd format."
    case LeagueError.InvalidDateTime(_) => "Enter a valid ISO date and time."
    case LeagueError.InvalidRole(_) => "Unknown user role."
    case LeagueError.InvalidPosition(_) => "Choose Goalkeeper, Defender, Midfielder or Forward."
    case LeagueError.InvalidFixtureStatus(_) => "Unknown fixture status."
    case LeagueError.InvalidEvent(_) => "Choose Goal, PenaltyGoal or OwnGoal."
    case LeagueError.InvalidFieldCount(expected, actual) =>
      s"Expected $expected CSV fields but found $actual."
    case other => consistencyText(other)

  private def consistencyText(error: LeagueError): String = error match
    case LeagueError.DuplicateId(entity) => s"Duplicate $entity ID."
    case LeagueError.UnknownId(entity) => s"Unknown $entity."
    case LeagueError.InvalidReference(entity, reference) => s"$entity references an unknown $reference."
    case LeagueError.InvalidRefereeRole(id) => s"Fixture ${id.value} must have a referee."
    case LeagueError.InconsistentFixtureStatus(id) => s"Fixture ${id.value} status disagrees with its result."
    case LeagueError.InconsistentResultReferee(id) => s"Fixture ${id.value} has an incorrect result recorder."
    case LeagueError.InconsistentMatchEvent(id) => s"Fixture ${id.value} contains an invalid goal event."
    case LeagueError.ScoreMismatch(id) => s"Goal events do not agree with the score for ${id.value}."
    case LeagueError.DuplicateShirtNumber(team, number) => s"Shirt $number is already used by team ${team.value}."
    case LeagueError.SquadFull(team) => s"Team ${team.value} already has 25 players."
    case _ => "The operation could not be completed."
