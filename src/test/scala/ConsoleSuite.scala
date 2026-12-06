import app.Application
import cli.ConsoleApp
import io.CsvParser
import model.*
import validation.{ErrorMessages, LeagueError}

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, Paths}
import java.security.MessageDigest
import java.time.{Clock, DayOfWeek, Instant, LocalDate, ZoneId}
import java.time.temporal.TemporalAdjusters
import scala.collection.mutable
import scala.jdk.CollectionConverters.*

class ConsoleSuite extends munit.FunSuite:
  private val clock = Clock.fixed(Instant.parse("2040-01-01T12:00:00Z"), ZoneId.systemDefault())
  private val sourceData = Paths.get("data").toAbsolutePath.normalize()

  // Never render credentials, even in an assertion failure or case-class toString.
  private final class Credential(val id: String, val password: String)

  private final class Script(lines: List[String], passwords: List[String]):
    private val input = mutable.Queue.from(lines)
    private val secretInput = mutable.Queue.from(passwords)
    private val output = new StringBuilder
    var passwordReads = 0
    def remainingLines: Int = input.size
    def text: String = output.toString
    def run(application: Application): Unit =
      ConsoleApp.run(application,
        () => if input.nonEmpty then Some(input.dequeue()) else None,
        value => { output.append(value); () },
        () => { passwordReads += 1; if secretInput.nonEmpty then Some(secretInput.dequeue()) else None })

  private def successful[A](value: Either[LeagueError, A]): A = value match
    case Right(result) => result
    case Left(error) => fail(ErrorMessages.text(error))

  private def regularFiles(directory: Path): List[Path] =
    val stream = Files.walk(directory)
    try stream.iterator().asScala.filter(path => Files.isRegularFile(path)).toList
    finally stream.close()

  private def fingerprints(directory: Path): Map[String, String] =
    regularFiles(directory).map { file =>
      val digest = MessageDigest.getInstance("SHA-256").digest(Files.readAllBytes(file))
      directory.relativize(file).toString -> digest.map(byte => f"${byte & 0xff}%02x").mkString
    }.toMap

  private def removeTree(directory: Path): Unit =
    val stream = Files.walk(directory)
    val paths = try stream.iterator().asScala.toList finally stream.close()
    paths.sortBy(_.getNameCount).reverse.foreach(path => Files.deleteIfExists(path))

  private def withCopiedData(test: (Path, Path) => Unit): Unit =
    val original = fingerprints(sourceData)
    val temporary = Files.createTempDirectory("riverside-console-test-").toAbsolutePath
    val data = Files.createDirectories(temporary.resolve("data"))
    val archives = temporary.resolve("archives")
    try
      regularFiles(sourceData).foreach { source =>
        val target = data.resolve(sourceData.relativize(source))
        Files.createDirectories(target.getParent)
        Files.copy(source, target)
      }
      test(data, archives)
    finally
      removeTree(temporary)
      assertEquals(fingerprints(sourceData), original, "CLI tests must not alter source data")

  private def open(data: Path, archives: Path): Application =
    successful(Application.open(data, archives, clock))

  private def credential(data: Path, id: UserId): Credential =
    Files.readAllLines(data.resolve("users.csv"), UTF_8).asScala.iterator
      .map(_.split(",", 2))
      .collectFirst { case fields if fields.length == 2 && fields(0).trim == id.value =>
        new Credential(fields(0).trim, fields(1))
      }.getOrElse(fail("No test credential for the selected account"))

  private def account(application: Application, role: Role): User =
    application.snapshot.users.values.toList.sortBy(_.id.value).find(_.role == role)
      .getOrElse(fail(s"No $role account in copied data"))

  private def assertNoSecrets(script: Script, credentials: Credential*): Unit =
    credentials.foreach { value =>
      if script.text.contains(value.password) then fail("Console output must not contain a password")
    }

  private def availableShirt(application: Application, teamId: TeamId): Int =
    val used = application.snapshot.playersByTeam(teamId).map(_.shirtNumber).toSet
    (1 to 99).find(number => !used.contains(number)).getOrElse(fail("No spare test shirt number"))

  private def withPlayableFixture(test: (Application, Path, Path, model.Fixture) => Unit): Unit =
    withCopiedData { (data, archives) =>
      val fixturePath = data.resolve("fixtures.csv")
      val lines = Files.readAllLines(fixturePath, UTF_8).asScala.toList
      val fixture = lines.flatMap(line => CsvParser.parseFixture(line).toOption)
        .find(_.status == FixtureStatus.Scheduled).getOrElse(fail("No scheduled test fixture"))
      // Only the temporary copy is changed; this makes UI wall-clock eligibility deterministic.
      val adjusted = lines.map { line =>
        val fields = CsvParser.splitLine(line)
        if fields.headOption.contains(fixture.id.value) then fields.updated(2, "2000-01-01T15:00").mkString(",")
        else line
      }
      Files.write(fixturePath, adjusted.asJava, UTF_8)
      val application = open(data, archives)
      val eligible = application.snapshot.findFixture(fixture.id).getOrElse(fail("Missing copied fixture"))
      test(application, data, archives, eligible)
    }

  test("EOF at sign-in closes cleanly") {
    withCopiedData { (data, archives) =>
      val script = new Script(Nil, Nil)
      script.run(open(data, archives))
      assert(script.text.contains("Input closed."))
      assert(script.text.endsWith("Goodbye." + System.lineSeparator()))
      assertEquals(script.passwordReads, 0)
    }
  }

  test("unknown IDs re-prompt and three incorrect passwords exit the entire CLI") {
    withCopiedData { (data, archives) =>
      val application = open(data, archives)
      val login = credential(data, account(application, Role.Manager).id)
      val script = new Script(List("", "not-a-user", "M99999", login.id, "1", "0"),
        List.fill(3)(login.password + "-incorrect"))
      script.run(application)
      assert(script.text.contains("Unknown user ID."))
      assert(script.text.contains("Three unsuccessful password attempts."))
      assert(!script.text.contains("Signed in as"))
      assertEquals(script.passwordReads, 3)
      assertEquals(script.remainingLines, 2)
      assertNoSecrets(script, new Credential(login.id, login.password + "-incorrect"))
    }
  }

  test("cancelling sign-in does not reset consecutive incorrect password attempts") {
    withCopiedData { (data, archives) =>
      val application = open(data, archives)
      val login = credential(data, account(application, Role.Manager).id)
      val wrong = "unique-incorrect-credential-for-cli-test"
      val script = new Script(List(login.id, login.id, "1"), List(wrong, wrong, "back", wrong))
      script.run(application)
      assert(script.text.contains("Three unsuccessful password attempts."))
      assert(!script.text.contains("Signed in as"))
      assert(!script.text.contains(wrong))
      assertEquals(script.passwordReads, 4)
      assertEquals(script.remainingLines, 1)
    }
  }

  test("bad menu, round and team inputs re-prompt while all shared views remain available") {
    withCopiedData { (data, archives) =>
      val application = open(data, archives)
      val manager = account(application, Role.Manager)
      val login = credential(data, manager.id)
      val teamId = successful(application.snapshot.managerTeam(manager.id))
      val script = new Script(List(login.id, "invalid", "1", "2", "round", "0", "19", "1",
        "3", "T99999", teamId.value, "4", "5", "2", "back", "3", "cancel", "0"), List(login.password))
      script.run(application)
      assert(script.text.contains("Invalid menu option."))
      assert(script.text.contains("Enter a whole number from 1 to 18."))
      assert(script.text.contains("Unknown team ID."))
      val header = script.text.linesIterator.find(line => line.trim.startsWith("Pos") && line.contains("Pts"))
        .getOrElse(fail("League table header was not printed"))
      assertEquals(header.split("\\|").map(_.trim).toList,
        List("Pos", "Team", "P", "W", "D", "L", "GF", "GA", "GD", "Pts"))
      application.snapshot.teams.values.foreach(team => assert(script.text.contains(team.name)))
      assert(script.text.contains("Fixtures - round 1"))
      assert(script.text.contains("Kick-off"))
      assert(script.text.contains("Top scorers (own goals excluded)"))
      assert(script.text.contains("My squad -"))
      assert(script.text.contains("Form (oldest to newest"))
      assert(script.text.toLowerCase.contains("next scheduled fixture"))
      assertEquals(script.remainingLines, 0)
      assertNoSecrets(script, login)
    }
  }

  test("logout returns to sign-in and role menus expose only their own operations") {
    withCopiedData { (data, archives) =>
      val application = open(data, archives)
      val manager = credential(data, account(application, Role.Manager).id)
      val referee = credential(data, account(application, Role.Referee).id)
      val admin = credential(data, account(application, Role.Admin).id)
      val script = new Script(List(manager.id, "9", referee.id, "5", "logout", admin.id, "0"),
        List(manager.password, referee.password, admin.password))
      script.run(application)
      val sessions = script.text.split("Logged out\\.").toList
      assertEquals(sessions.size, 3)
      sessions match
        case managerView :: refereeView :: adminView :: Nil =>
          assert(managerView.contains("My squad"))
          assert(managerView.contains("Register player"))
          assert(!managerView.contains("Record result") && !managerView.contains("Start new season"))
          assert(refereeView.contains("My fixtures"))
          assert(refereeView.contains("Record result"))
          assert(!refereeView.contains("Register player") && !refereeView.contains("Start new season"))
          assert(adminView.contains("Start new season"))
          assert(!adminView.contains("Register player") && !adminView.contains("Record result"))
        case _ => fail("Expected three separate login sessions")
      assertEquals(script.passwordReads, 3)
      assertNoSecrets(script, manager, referee, admin)
    }
  }

  test("password cancellation and EOF do not authenticate or consume all three attempts") {
    withCopiedData { (data, archives) =>
      val application = open(data, archives)
      val login = credential(data, account(application, Role.Manager).id)
      val cancel = new Script(List(login.id, "exit"), List("back"))
      cancel.run(application)
      assert(!cancel.text.contains("Signed in as"))
      assertEquals(cancel.passwordReads, 1)
      val eof = new Script(List(login.id, "1"), Nil)
      eof.run(application)
      assert(eof.text.contains("Input closed."))
      assert(!eof.text.contains("Signed in as"))
      assertEquals(eof.passwordReads, 1)
      assertEquals(eof.remainingLines, 1)
    }
  }

  test("manager registration validates scalar fields and persists only to the temporary copy") {
    withCopiedData { (data, archives) =>
      val application = open(data, archives)
      val manager = account(application, Role.Manager)
      val login = credential(data, manager.id)
      val teamId = successful(application.snapshot.managerTeam(manager.id))
      val beforeCount = application.snapshot.players.size
      val number = availableShirt(application, teamId)
      val occupied = application.snapshot.playersByTeam(teamId).headOption
        .map(_.shirtNumber).getOrElse(fail("Expected an existing squad"))
      val script = new Script(List(login.id, "6", "", "123", "Console Test Player",
        "not-a-date", "2001-02-29", "2000-02-29", "striker", "9", "forward",
        "0", "100", "not-a-number", occupied.toString, number.toString, "0"), List(login.password))
      script.run(application)
      assert(script.text.contains("Enter a valid date in YYYY-MM-DD format."))
      assert(script.text.contains("That shirt number is already in use"))
      assert(script.text.contains("Player registered and saved successfully."))
      assert(!script.text.contains("Team ID:"), "Registration must never offer a different team")
      assertEquals(application.snapshot.players.size, beforeCount + 1)
      val registered = application.snapshot.players.values.find(_.name == "Console Test Player")
        .getOrElse(fail("Registered player was not added"))
      assertEquals(registered.teamId, teamId)
      assertEquals(registered.dateOfBirth, LocalDate.of(2000, 2, 29))
      assertEquals(registered.position, Position.Forward)
      assertEquals(registered.shirtNumber, number)
      assertEquals(open(data, archives).snapshot.findPlayer(registered.playerId), Some(registered))
      assertNoSecrets(script, login)
    }
  }

  test("future birth dates are rejected by the service and the operation can be cancelled") {
    withCopiedData { (data, archives) =>
      val application = open(data, archives)
      val manager = account(application, Role.Manager)
      val login = credential(data, manager.id)
      val teamId = successful(application.snapshot.managerTeam(manager.id))
      val before = fingerprints(data)
      val script = new Script(List(login.id, "6", "Future Player", "2999-01-01", "Forward",
        availableShirt(application, teamId).toString, "back", "0"), List(login.password))
      script.run(application)
      assert(script.text.contains("Error:"))
      assert(script.text.contains("Please try the operation again"))
      assert(script.text.contains("Operation cancelled."))
      assert(!application.snapshot.players.values.exists(_.name == "Future Player"))
      assertEquals(fingerprints(data), before)
      assertNoSecrets(script, login)
    }
  }

  test("EOF midway through registration cancels without saving") {
    withCopiedData { (data, archives) =>
      val application = open(data, archives)
      val login = credential(data, account(application, Role.Manager).id)
      val before = fingerprints(data)
      val script = new Script(List(login.id, "6", "Incomplete Player"), List(login.password))
      script.run(application)
      assert(script.text.contains("Input closed."))
      assert(!script.text.contains("Player registered and saved successfully."))
      assertEquals(fingerprints(data), before)
      assertNoSecrets(script, login)
    }
  }

  test("assigned referee records and reloads a 0:0 result without any goal-event prompts") {
    withPlayableFixture { (application, data, archives, fixture) =>
      val login = credential(data, fixture.refereeId)
      val played = application.snapshot.fixtures.values.find(_.status == FixtureStatus.Played)
        .map(_.id.value).getOrElse(fail("Expected an already played fixture"))
      val script = new Script(List(login.id, "6", "F99999", played, fixture.id.value,
        "-1", "goals", "999999999999999", "0", "x", "0", "0"), List(login.password))
      script.run(application)
      assert(script.text.contains("Choose an eligible fixture ID"))
      assert(script.text.contains("Result and goal events saved successfully."))
      assert(!script.text.contains("Goal minute") && !script.text.contains("Scoring player ID"))
      val persisted = open(data, archives).snapshot
      val result = persisted.findResult(fixture.id).getOrElse(fail("Result was not persisted"))
      assertEquals(result.homeGoals, 0)
      assertEquals(result.awayGoals, 0)
      assertEquals(result.recordedBy, fixture.refereeId)
      assertEquals(persisted.findFixture(fixture.id).map(_.status), Some(FixtureStatus.Played))
      assertEquals(persisted.findEvents(fixture.id), Nil)
      assertNoSecrets(script, login)
    }
  }

  test("event validation supports all goal types and a score mismatch retries the operation") {
    withPlayableFixture { (application, data, archives, fixture) =>
      val login = credential(data, fixture.refereeId)
      val home = application.snapshot.playersByTeam(fixture.homeTeamId).headOption
        .getOrElse(fail("No home player"))
      val away = application.snapshot.playersByTeam(fixture.awayTeamId).headOption
        .getOrElse(fail("No away player"))
      val other = application.snapshot.players.values.find(p => p.teamId != fixture.homeTeamId && p.teamId != fixture.awayTeamId)
        .getOrElse(fail("No non-participating player"))
      val script = new Script(List(login.id, "6", fixture.id.value, "1", "0", "10", home.playerId.value, "OwnGoal",
        fixture.id.value, "3", "0",
        "0", "91", "minute", "15", other.playerId.value, "P99999", home.playerId.value, "yellow", "4", "Goal",
        "45", home.playerId.value, "PenaltyGoal",
        "90", away.playerId.value, "OwnGoal", "0"), List(login.password))
      script.run(application)
      assert(script.text.contains("Please try the operation again"))
      assert(script.text.contains("Enter a whole number from 1 to 90."))
      assert(script.text.contains("Choose a player ID from one of the two participating teams."))
      assert(script.text.contains("Choose one of: 1=Goal, 2=PenaltyGoal, 3=OwnGoal."))
      assert(script.text.contains("Result and goal events saved successfully."))
      val persisted = open(data, archives).snapshot
      val result = persisted.findResult(fixture.id).getOrElse(fail("Corrected result was not persisted"))
      assertEquals((result.homeGoals, result.awayGoals), (3, 0))
      val events = persisted.findEvents(fixture.id)
      assertEquals(events.size, 3)
      assertEquals(events.map(_.eventType).toSet, Set(EventType.Goal, EventType.PenaltyGoal, EventType.OwnGoal))
      assertEquals(events.find(_.eventType == EventType.OwnGoal).map(_.teamId), Some(fixture.awayTeamId))
      assertNoSecrets(script, login)
    }
  }

  test("admin date and archive prompts validate and declining confirmation leaves data untouched") {
    withCopiedData { (data, archives) =>
      val application = open(data, archives)
      val login = credential(data, account(application, Role.Admin).id)
      val saturday = LocalDate.of(2040, 1, 1).`with`(TemporalAdjusters.nextOrSame(DayOfWeek.SATURDAY))
      val before = fingerprints(data)
      val script = new Script(List(login.id, "5", "not-a-date", saturday.plusDays(1).toString,
        saturday.toString, "../bad", "", "maybe", "no", "0"), List(login.password))
      script.run(application)
      assert(script.text.contains("The first date must be a Saturday."))
      assert(script.text.contains(s"Archive year/name [${application.seasonName}]:"))
      assert(script.text.contains("no paths."))
      assert(script.text.contains("Enter yes or no"))
      assert(script.text.contains("Operation cancelled."))
      assertEquals(fingerprints(data), before)
      assert(!Files.exists(archives) || regularFiles(archives).isEmpty)
      assertNoSecrets(script, login)
    }
  }

  test("admin confirmation starts a new season and archives only under the temporary root") {
    withCopiedData { (data, archives) =>
      val application = open(data, archives)
      val login = credential(data, account(application, Role.Admin).id)
      val saturday = LocalDate.of(2040, 1, 1).`with`(TemporalAdjusters.nextOrSame(DayOfWeek.SATURDAY))
      val playerCount = application.snapshot.players.size
      val script = new Script(List(login.id, "5", saturday.toString, "", "yes", "0"), List(login.password))
      script.run(application)
      assert(script.text.contains("New season saved. Previous season archived at:"))
      assert(Files.isDirectory(archives) && regularFiles(archives).nonEmpty)
      val persisted = open(data, archives).snapshot
      assertEquals(persisted.players.size, playerCount)
      assertEquals(persisted.fixtures.size, 90)
      assert(persisted.fixtures.values.forall(_.status == FixtureStatus.Scheduled))
      assert(persisted.fixtures.values.exists(_.kickOff.toLocalDate == saturday))
      assert(persisted.results.isEmpty)
      assert(persisted.allEvents.isEmpty)
      assertNoSecrets(script, login)
    }
  }
