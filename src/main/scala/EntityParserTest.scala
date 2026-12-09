import CheckReport.{Check, Group}
import io.CsvParser.*

/** Checks that each CSV row parser accepts a valid record and rejects malformed ones. */
object EntityParserChecks:
  def groups: List[Group] = List(
    "Team" -> teams,
    "Player" -> players,
    "User" -> users,
    "Fixture" -> fixtures,
    "Result" -> results,
    "MatchEvent" -> matchEvents
  )

  private def teams: List[Check] = List(
    ("Valid Team", parseTeam("T001,Team A,Park A,1998").isRight),
    ("Invalid founded year", parseTeam("T001,Team A,Park A,abc").isLeft),
    ("Missing Team field", parseTeam("T001,Team A,Park A").isLeft)
  )

  private def players: List[Check] = List(
    ("Valid Player", parsePlayer("P0001,T001,Tom,2005-06-15,Forward,7").isRight),
    ("Invalid Player date", parsePlayer("P0001,T001,Tom,2005-02-30,Forward,7").isLeft),
    ("Invalid shirt number", parsePlayer("P0001,T001,Tom,2005-06-15,Forward,100").isLeft),
    ("Invalid Position", parsePlayer("P0001,T001,Tom,2005-06-15,Unknown,7").isLeft)
  )

  private def users: List[Check] = List(
    ("Valid Manager", parseUser("M001,Tom,Manager,T001,hash1,hash2").isRight),
    ("Valid Admin", parseUser("A001,Tom,Admin,,hash1,hash2").isRight),
    ("Valid Referee", parseUser("R001,Tom,Referee,,hash1,hash2").isRight),
    ("Manager without team", parseUser("M001,Tom,TeamManager,,hash1").isLeft),
    ("Referee with team", parseUser("R001,Tom,Referee,T001,hash1").isLeft)
  )

  private def fixtures: List[Check] = List(
    ("Valid Fixture", parseFixture("F001,1,2026-09-05T15:00,T001,T002,R001,Scheduled").isRight),
    ("Invalid round", parseFixture("F001,19,2026-09-05T15:00,T001,T002,R001,Scheduled").isLeft),
    ("Same teams", parseFixture("F001,1,2026-09-05T15:00,T001,T001,R001,Scheduled").isLeft),
    ("Invalid status", parseFixture("F001,1,2026-09-05T15:00,T001,T002,R001,Unknown").isLeft)
  )

  private def results: List[Check] = List(
    ("Valid Result", parseResult("F001,2,1,R001,2026-09-05T17:00").isRight),
    ("Negative score", parseResult("F001,-1,1,R001,2026-09-05T17:00").isLeft),
    ("Invalid recorded time", parseResult("F001,2,1,R001,invalid").isLeft)
  )

  private def matchEvents: List[Check] = List(
    ("Valid Goal", parseMatchEvent("F001,45,T001,P0001,Goal").isRight),
    ("Valid OwnGoal", parseMatchEvent("F001,90,T001,P0001,OwnGoal").isRight),
    ("Invalid minute", parseMatchEvent("F001,91,T001,P0001,Goal").isLeft),
    ("Invalid EventType", parseMatchEvent("F001,45,T001,P0001,Unknown").isLeft)
  )

@main def entityParserTest(): Unit = CheckReport.run("ENTITY PARSER", EntityParserChecks.groups)
