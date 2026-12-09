import CheckReport.{Check, Group}
import java.time.{LocalDate, LocalDateTime}
import model.*
import validation.*

/** Boundary checks for the smart constructors that guard every model entity. */
object ValidationChecks:
  private val homeTeam = TeamId("T001")
  private val awayTeam = TeamId("T002")
  private val playerId = PlayerId("P0001")
  private val fixtureId = FixtureId("F001")
  private val refereeId = UserId("R001")
  private val managerId = UserId("M001")
  private val dateOfBirth = LocalDate.parse("2005-06-15")
  private val kickOff = LocalDateTime.parse("2026-10-31T15:00")
  private val recordedAt = LocalDateTime.parse("2026-10-31T17:00")

  def groups: List[Group] = List(
    "Player Tests" -> shirtNumbers,
    "MatchEvent Tests" -> eventMinutes,
    "Fixture Round Tests" -> fixtureRounds,
    "Result Tests" -> scores,
    "User Tests" -> userTeams,
    "Fixture Team Tests" -> fixtureTeams
  )

  private def outcome[A](name: String, result: Either[LeagueError, A], expectedRight: Boolean): Check =
    (s"$name: $result", result.isRight == expectedRight)

  private def fixture(round: Int, home: TeamId, away: TeamId): Either[LeagueError, Fixture] =
    Fixture.create(fixtureId, round, kickOff, home, away, refereeId, FixtureStatus.Scheduled)

  private def shirtNumbers: List[Check] =
    List(0, 1, 99, 100).map { number =>
      val result = Player.create(playerId, homeTeam, "Test Player", dateOfBirth, Position.Forward, number)
      outcome(s"Shirt number = $number", result, number >= 1 && number <= 99)
    }

  private def eventMinutes: List[Check] =
    List(0, 1, 90, 91).map { minute =>
      val result = MatchEvent.create(fixtureId, minute, homeTeam, playerId, EventType.Goal)
      outcome(s"Minute = $minute", result, minute >= 1 && minute <= 90)
    }

  private def fixtureRounds: List[Check] =
    List(0, 1, 18, 19).map { round =>
      outcome(s"Round = $round", fixture(round, homeTeam, awayTeam), round >= 1 && round <= 18)
    }

  private def scores: List[Check] =
    List((-1, 2), (2, -1), (0, 0), (2, 1)).map { case (home, away) =>
      val result = Result.create(fixtureId, home, away, refereeId, recordedAt)
      outcome(s"Score = $home : $away", result, home >= 0 && away >= 0)
    }

  private def userTeams: List[Check] =
    List(
      (Role.Manager, Some(homeTeam), true),
      (Role.Manager, None, false),
      (Role.Referee, Some(homeTeam), false),
      (Role.Referee, None, true),
      (Role.Admin, Some(homeTeam), false),
      (Role.Admin, None, true)
    ).map { case (role, team, expected) =>
      val result = User.create(managerId, "Test User", role, team, "test-password-hash")
      outcome(s"Role = $role, Team = $team", result, expected)
    }

  private def fixtureTeams: List[Check] = List(
    outcome("Different teams", fixture(1, homeTeam, awayTeam), true),
    outcome("Same home and away team", fixture(1, homeTeam, homeTeam), false),
    outcome("Invalid round and same teams - fail fast", fixture(0, homeTeam, homeTeam), false)
  )

@main def validationTest(): Unit = CheckReport.run("VALIDATION", ValidationChecks.groups)
