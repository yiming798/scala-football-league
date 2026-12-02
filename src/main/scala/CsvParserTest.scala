
import io.CsvParser.*
import model.*
import java.time.{LocalDate, LocalDateTime}

@main def csvParserTest(): Unit =

  var passed = 0
  var failed = 0

  def check(name: String, condition: Boolean): Unit =
    if condition then
      passed += 1
      println(s"[PASS] $name")
    else
      failed += 1
      println(s"[FAIL] $name")

  // ====================================
  // 1. CSV Splitting (5 tests)
  // ====================================

  println("\n===== CSV Splitting =====")

  check(
    "Normal CSV line",
    splitLine("A,B,C").toList ==
      List("A", "B", "C")
  )

  check(
    "Empty middle field",
    splitLine("A,,C").toList ==
      List("A", "", "C")
  )

  check(
    "Empty trailing fields",
    splitLine("A,B,,").toList ==
      List("A", "B", "", "")
  )

  check(
    "Manager with password commas",
    splitStaffLine(
      "M001,Tom,TeamManager,T001,hash1,hash2"
    ).toList ==
      List("M001", "Tom", "TeamManager", "T001", "hash1,hash2")
  )

  check(
    "Referee without team",
    splitStaffLine(
      "R001,Tom,Referee,,hash1,hash2"
    ).toList ==
      List("R001", "Tom", "Referee", "", "hash1,hash2")
  )


  // ====================================
  // 2. Integer Parsing (6 tests)
  // ====================================

  println("\n===== Integer Parsing =====")

  check("Positive integer",
    parseInt("7") == Right(7))

  check("Zero",
    parseInt("0") == Right(0))

  check("Negative integer",
    parseInt("-1") == Right(-1))

  check("Invalid integer",
    parseInt("seven").isLeft)

  check("Decimal as integer",
    parseInt("3.5").isLeft)

  check("Empty integer",
    parseInt("").isLeft)


  // ====================================
  // 3. LocalDate Parsing (4 tests)
  // ====================================

  println("\n===== Date Parsing =====")

  check(
    "Valid date",
    parseDate("2005-06-15") ==
      Right(LocalDate.of(2005, 6, 15))
  )

  check("Invalid day",
    parseDate("2026-02-30").isLeft)

  check("Invalid month",
    parseDate("2026-13-01").isLeft)

  check("Empty date",
    parseDate("").isLeft)


  // ====================================
  // 4. LocalDateTime Parsing (4 tests)
  // ====================================

  println("\n===== DateTime Parsing =====")

  check(
    "Valid date time",
    parseDateTime("2026-09-05T15:00") ==
      Right(LocalDateTime.of(2026, 9, 5, 15, 0))
  )

  check("Missing time",
    parseDateTime("2026-09-05").isLeft)

  check("Invalid hour",
    parseDateTime("2026-09-05T25:00").isLeft)

  check("Empty date time",
    parseDateTime("").isLeft)


  // ====================================
  // 5. Role Parsing (4 tests)
  // ====================================

  println("\n===== Role Parsing =====")

  check(
    "Administrator",
    parseRole("Admin") ==
      Right(Role.Admin)
  )

  check(
    "Referee",
    parseRole("Referee") ==
      Right(Role.Referee)
  )

  check(
    "TeamManager",
    parseRole("Manager") ==
      Right(Role.Manager)
  )

  check("Invalid role",
    parseRole("Unknown").isLeft)


  // ====================================
  // 6. Position Parsing (6 tests)
  // ====================================

  println("\n===== Position Parsing =====")

  check(
    "Goalkeeper",
    parsePosition("Goalkeeper") ==
      Right(Position.Goalkeeper)
  )

  check(
    "Defender",
    parsePosition("Defender") ==
      Right(Position.Defender)
  )

  check(
    "Midfielder",
    parsePosition("Midfielder") ==
      Right(Position.Midfielder)
  )

  check(
    "Forward",
    parsePosition("Forward") ==
      Right(Position.Forward)
  )

  check("Invalid position",
    parsePosition("Unknown").isLeft)

  check("Incorrect case",
    parsePosition("forward").isLeft)


  // ====================================
  // 7. FixtureStatus Parsing (3 tests)
  // ====================================

  println("\n===== FixtureStatus Parsing =====")

  check(
    "Scheduled",
    parseFixtureStatus("Scheduled") ==
      Right(FixtureStatus.Scheduled)
  )

  check(
    "Played",
    parseFixtureStatus("Played") ==
      Right(FixtureStatus.Played)
  )

  check("Invalid fixture status",
    parseFixtureStatus("Unknown").isLeft)


  // ====================================
  // 8. EventType Parsing (4 tests)
  // ====================================

  println("\n===== EventType Parsing =====")

  check(
    "Goal",
    parseEventType("Goal") ==
      Right(EventType.Goal)
  )

  check(
    "PenaltyGoal",
    parseEventType("PenaltyGoal") ==
      Right(EventType.PenaltyGoal)
  )

  check(
    "OwnGoal",
    parseEventType("OwnGoal") ==
      Right(EventType.OwnGoal)
  )

  check("Invalid event type",
    parseEventType("Unknown").isLeft)


  // ====================================
  // 9. Optional TeamId Parsing (2 tests)
  // ====================================

  println("\n===== Optional TeamId Parsing =====")

  check(
    "Non-empty TeamId",
    parseOptionalTeamId("T001") ==
      Some(TeamId("T001"))
  )

  check(
    "Empty TeamId",
    parseOptionalTeamId("") == None
  )


  // ====================================
  // 10. File Reading (2 tests)
  // ====================================

  println("\n===== File Reading =====")

  check(
    "Load teams.csv",
    io.DataLoader.readLines("data/teams.csv")
      .toOption.exists(_.size == 10)
  )

  check(
    "Missing file",
    io.DataLoader.readLines("data/nonexistent_test.csv")
      .isFailure
  )


  // ====================================
  // Test Summary
  // ====================================

  println("\n================================")
  println("      CSV PARSER TEST SUMMARY")
  println("================================")
  println(s"Total:  ${passed + failed}")
  println(s"Passed: $passed")
  println(s"Failed: $failed")
  println("================================")

  assert(failed == 0, s"$failed tests failed")
