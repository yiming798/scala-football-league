
import model.*
import validation.*
import java.time.{LocalDate, LocalDateTime}

@main def validationTest(): Unit =

  // ==============================
  // Common Test Data
  // ==============================

  val team1 = TeamId("T001")
  val team2 = TeamId("T002")
  val playerId = PlayerId("P0001")
  val fixtureId = FixtureId("F001")
  val refereeId = UserId("R001")
  val managerId = UserId("M001")

  val dateOfBirth = LocalDate.parse("2005-06-15")
  val kickOff = LocalDateTime.parse("2026-10-31T15:00")
  val recordedAt = LocalDateTime.parse("2026-10-31T17:00")

  var passed = 0
  var failed = 0

  def check[A](
                name: String,
                result: Either[LeagueError, A],
                expectedRight: Boolean
              ): Unit =
    if result.isRight == expectedRight then
      passed += 1
      println(s"[PASS] $name: $result")
    else
      failed += 1
      println(s"[FAIL] $name: $result")


  // ==============================
  // 1. Player Tests (4)
  // ==============================

  println("\n===== Player Tests =====")

  List(0, 1, 99, 100).foreach { number =>

    val result = Player.create(
      playerId,
      team1,
      "Test Player",
      dateOfBirth,
      Position.Forward,
      number
    )

    check(
      s"Shirt number = $number",
      result,
      number >= 1 && number <= 99
    )
  }


  // ==============================
  // 2. MatchEvent Tests (4)
  // ==============================

  println("\n===== MatchEvent Tests =====")

  List(0, 1, 90, 91).foreach { minute =>

    val result = MatchEvent.create(
      fixtureId,
      minute,
      team1,
      playerId,
      EventType.Goal
    )

    check(
      s"Minute = $minute",
      result,
      minute >= 1 && minute <= 90
    )
  }


  // ==============================
  // 3. Fixture Round Tests (4)
  // ==============================

  println("\n===== Fixture Round Tests =====")

  List(0, 1, 18, 19).foreach { round =>

    val result = Fixture.create(
      fixtureId,
      round,
      kickOff,
      team1,
      team2,
      refereeId,
      FixtureStatus.Scheduled
    )

    check(
      s"Round = $round",
      result,
      round >= 1 && round <= 18
    )
  }


  // ==============================
  // 4. Result Tests (4)
  // ==============================

  println("\n===== Result Tests =====")

  List(
    (-1, 2),
    (2, -1),
    (0, 0),
    (2, 1)
  ).foreach { case (home, away) =>

    val result = Result.create(
      fixtureId,
      home,
      away,
      refereeId,
      recordedAt
    )

    check(
      s"Score = $home : $away",
      result,
      home >= 0 && away >= 0
    )
  }


  // ==============================
  // 5. User Tests (6)
  // ==============================

  println("\n===== User Tests =====")

  val userCases = List(
    (Role.Manager, Some(team1), true),
    (Role.Manager, None, false),
    (Role.Referee, Some(team1), false),
    (Role.Referee, None, true),
    (Role.Admin, Some(team1), false),
    (Role.Admin, None, true)
  )

  userCases.foreach { case (role, team, expected) =>

    val result = User.create(
      managerId,
      "Test User",
      role,
      team,
      "test-password-hash"
    )

    check(
      s"Role = $role, Team = $team",
      result,
      expected
    )
  }


  // ==============================
  // 6. Fixture Team Tests (3)
  // ==============================

  println("\n===== Fixture Team Tests =====")

  check(
    "Different teams",
    Fixture.create(
      fixtureId,
      1,
      kickOff,
      team1,
      team2,
      refereeId,
      FixtureStatus.Scheduled
    ),
    true
  )

  check(
    "Same home and away team",
    Fixture.create(
      fixtureId,
      1,
      kickOff,
      team1,
      team1,
      refereeId,
      FixtureStatus.Scheduled
    ),
    false
  )

  val multipleErrors = Fixture.create(
    fixtureId,
    0,
    kickOff,
    team1,
    team1,
    refereeId,
    FixtureStatus.Scheduled
  )

  check(
    "Invalid round and same teams - fail fast",
    multipleErrors,
    false
  )

  println(s"First error returned: $multipleErrors")


  // ==============================
  // Test Summary
  // ==============================

  println("\n==============================")
  println("     VALIDATION TEST SUMMARY")
  println("==============================")
  println(s"Total:  ${passed + failed}")
  println(s"Passed: $passed")
  println(s"Failed: $failed")
  println("==============================")

  assert(failed == 0, s"$failed validation tests failed")
