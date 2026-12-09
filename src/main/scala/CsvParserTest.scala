import CheckReport.{Check, Group}
import io.CsvParser.*
import io.DataLoader
import java.time.{LocalDate, LocalDateTime}
import model.*

/** Checks for the low-level CSV parsers: line splitting, numbers, dates and enumerations. */
object CsvParserChecks:
  def groups: List[Group] = List(
    "CSV Splitting" -> lineSplitting,
    "Integer Parsing" -> integers,
    "Date Parsing" -> dates,
    "DateTime Parsing" -> dateTimes,
    "Role Parsing" -> roles,
    "Position Parsing" -> positions,
    "FixtureStatus Parsing" -> fixtureStatuses,
    "EventType Parsing" -> eventTypes,
    "Optional TeamId Parsing" -> optionalTeamIds,
    "File Reading" -> fileReading
  )

  private def lineSplitting: List[Check] = List(
    ("Normal CSV line", splitLine("A,B,C").toList == List("A", "B", "C")),
    ("Empty middle field", splitLine("A,,C").toList == List("A", "", "C")),
    ("Empty trailing fields", splitLine("A,B,,").toList == List("A", "B", "", "")),
    ("Manager with password commas",
      splitStaffLine("M001,Tom,TeamManager,T001,hash1,hash2").toList ==
        List("M001", "Tom", "TeamManager", "T001", "hash1,hash2")),
    ("Referee without team",
      splitStaffLine("R001,Tom,Referee,,hash1,hash2").toList ==
        List("R001", "Tom", "Referee", "", "hash1,hash2"))
  )

  private def integers: List[Check] = List(
    ("Positive integer", parseInt("7") == Right(7)),
    ("Zero", parseInt("0") == Right(0)),
    ("Negative integer", parseInt("-1") == Right(-1)),
    ("Invalid integer", parseInt("seven").isLeft),
    ("Decimal as integer", parseInt("3.5").isLeft),
    ("Empty integer", parseInt("").isLeft)
  )

  private def dates: List[Check] = List(
    ("Valid date", parseDate("2005-06-15") == Right(LocalDate.of(2005, 6, 15))),
    ("Invalid day", parseDate("2026-02-30").isLeft),
    ("Invalid month", parseDate("2026-13-01").isLeft),
    ("Empty date", parseDate("").isLeft)
  )

  private def dateTimes: List[Check] = List(
    ("Valid date time", parseDateTime("2026-09-05T15:00") == Right(LocalDateTime.of(2026, 9, 5, 15, 0))),
    ("Missing time", parseDateTime("2026-09-05").isLeft),
    ("Invalid hour", parseDateTime("2026-09-05T25:00").isLeft),
    ("Empty date time", parseDateTime("").isLeft)
  )

  private def roles: List[Check] = List(
    ("Administrator", parseRole("Admin") == Right(Role.Admin)),
    ("Referee", parseRole("Referee") == Right(Role.Referee)),
    ("TeamManager", parseRole("Manager") == Right(Role.Manager)),
    ("Invalid role", parseRole("Unknown").isLeft)
  )

  private def positions: List[Check] = List(
    ("Goalkeeper", parsePosition("Goalkeeper") == Right(Position.Goalkeeper)),
    ("Defender", parsePosition("Defender") == Right(Position.Defender)),
    ("Midfielder", parsePosition("Midfielder") == Right(Position.Midfielder)),
    ("Forward", parsePosition("Forward") == Right(Position.Forward)),
    ("Invalid position", parsePosition("Unknown").isLeft),
    ("Incorrect case", parsePosition("forward").isLeft)
  )

  private def fixtureStatuses: List[Check] = List(
    ("Scheduled", parseFixtureStatus("Scheduled") == Right(FixtureStatus.Scheduled)),
    ("Played", parseFixtureStatus("Played") == Right(FixtureStatus.Played)),
    ("Invalid fixture status", parseFixtureStatus("Unknown").isLeft)
  )

  private def eventTypes: List[Check] = List(
    ("Goal", parseEventType("Goal") == Right(EventType.Goal)),
    ("PenaltyGoal", parseEventType("PenaltyGoal") == Right(EventType.PenaltyGoal)),
    ("OwnGoal", parseEventType("OwnGoal") == Right(EventType.OwnGoal)),
    ("Invalid event type", parseEventType("Unknown").isLeft)
  )

  private def optionalTeamIds: List[Check] = List(
    ("Non-empty TeamId", parseOptionalTeamId("T001") == Some(TeamId("T001"))),
    ("Empty TeamId", parseOptionalTeamId("") == None)
  )

  private def fileReading: List[Check] = List(
    ("Load teams.csv", DataLoader.readLines("data/teams.csv").toOption.exists(_.size == 10)),
    ("Missing file", DataLoader.readLines("data/nonexistent_test.csv").isFailure)
  )

@main def csvParserTest(): Unit = CheckReport.run("CSV PARSER", CsvParserChecks.groups)
