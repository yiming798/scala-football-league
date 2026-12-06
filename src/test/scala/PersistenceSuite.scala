import core.League
import io.{CsvParser, DataLoader, DataWriter, LeagueLoadResult}
import model.{Fixture as MatchFixture, *}
import validation.LeagueError

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, Paths, StandardOpenOption}
import java.time.{LocalDate, LocalDateTime}
import scala.jdk.CollectionConverters.*

class PersistenceSuite extends munit.FunSuite {
  private val files = List("players.csv", "teams.csv", "fixtures.csv", "results.csv", "staff.csv", "events.csv")
  private val seasonFiles = List("fixtures.csv", "results.csv", "events.csv")
  private val home = Team(TeamId("T01"), "Éire Town", "Riverside Park", 1900)
  private val away = Team(TeamId("T02"), "Away Town", "Away Park", 1901)
  private val admin = UserId("A001")
  private val manager = UserId("M001")
  private val referee = UserId("R001")
  private val kickoff = LocalDateTime.of(2026, 9, 5, 15, 0)
  private val fixtureId = FixtureId("F001")

  private def value[A](result: Either[LeagueError, A]): A =
    result.fold(_ => fail("Expected a successful operation"), identity)

  private def withDirectory(test: Path => Unit): Unit =
    val root = Files.createTempDirectory("league-persistence-")
    try test(root)
    finally
      val paths = Files.walk(root)
      try paths.iterator().asScala.toList.sortBy(_.getNameCount).reverse.foreach(Files.deleteIfExists(_))
      finally paths.close()

  private def children(directory: Path): Set[String] =
    val paths = Files.list(directory)
    try paths.iterator().asScala.map(_.getFileName.toString).toSet
    finally paths.close()

  private def snapshot(directory: Path, names: List[String] = files): Map[String, Vector[Byte]] =
    names.map(name => name -> Files.readAllBytes(directory.resolve(name)).toVector).toMap

  private def unchanged(directory: Path, expected: Map[String, Vector[Byte]]): Unit =
    val matches = snapshot(directory, expected.keys.toList) == expected
    assert(matches, "Existing file bytes must be preserved")

  private def loaded(directory: Path): League =
    val result = value(DataLoader.loadLeague(directory))
    assertEquals(result.errors, Nil)
    result.league

  private def sameLeague(actual: League, expected: League): Unit =
    assertEquals(actual.players, expected.players)
    assertEquals(actual.teams, expected.teams)
    assertEquals(actual.fixtures, expected.fixtures)
    assertEquals(actual.results, expected.results)
    val eventKey = (event: MatchEvent) => (event.id.value, event.minute, event.teamId.value, event.playerId.value, event.eventType.toString)
    assertEquals(actual.allEvents.sortBy(eventKey), expected.allEvents.sortBy(eventKey))
    // A failed assertion must never print stored hashes.
    val matchingUsers = actual.users == expected.users
    assert(matchingUsers, "Staff identities and encoded hashes must roundtrip unchanged")

  private def base: League =
    val players = List(
      value(Player.create(PlayerId("P0001"), home.id, "Élodie O’Neill", LocalDate.of(2000, 1, 1), Position.Forward, 7)),
      value(Player.create(PlayerId("P0002"), away.id, "Alex Lee", LocalDate.of(2000, 2, 2), Position.Defender, 8)))
    val users = List(
      value(User.create(admin, "Test Administrator", Role.Admin, None, "example,hash,with,commas")),
      value(User.create(manager, "Test Manager", Role.Manager, Some(home.id), "manager-hash")),
      value(User.create(referee, "Test Referee", Role.Referee, None, "referee-hash")))
    val fixture = value(MatchFixture.create(fixtureId, 1, kickoff, home.id, away.id, referee, FixtureStatus.Scheduled))
    value(League.fromRecords(players, List(away, home), List(fixture), users, Nil, Nil))

  private def played: League =
    val events = List(
      value(MatchEvent.create(fixtureId, 30, away.id, PlayerId("P0002"), EventType.OwnGoal)),
      value(MatchEvent.create(fixtureId, 10, home.id, PlayerId("P0001"), EventType.Goal)),
      value(MatchEvent.create(fixtureId, 20, away.id, PlayerId("P0002"), EventType.PenaltyGoal)))
    value(base.recordResult(referee, fixtureId, 2, 1, events, kickoff.plusHours(2)))

  test("six UTF-8 files roundtrip with original columns, canonical roles and intact hashes") {
    withDirectory { directory =>
      Files.writeString(directory.resolve("users.csv"), "non-owned credential file", UTF_8)
      val original = played
      value(DataWriter.saveLeague(original, directory))
      sameLeague(loaded(directory), original)
      assertEquals(children(directory), files.toSet + "users.csv")
      assertEquals(Files.readString(directory.resolve("users.csv"), UTF_8), "non-owned credential file")
      assertEquals(Files.readAllLines(directory.resolve("teams.csv"), UTF_8).asScala.head,
        "T01,Éire Town,Riverside Park,1900")
      assertEquals(Files.readAllLines(directory.resolve("fixtures.csv"), UTF_8).asScala.head,
        "F001,1,2026-09-05T15:00,T01,T02,R001,Played")
      val staff = Files.readAllLines(directory.resolve("staff.csv"), UTF_8).asScala.map(CsvParser.splitStaffLine)
      assertEquals(staff.map(_(2)).toList, List("Administrator", "TeamManager", "Referee"))
      val hashesMatch = staff.forall(row => row(4) == original.users(UserId(row(0))).passwordHash)
      assert(hashesMatch, "The fifth staff field must retain every hash comma")
      assertEquals(value(DataLoader.loadEvents(directory)).validRecords.map(_.minute), List(10, 20, 30))
    }
  }

  test("saving twice, including reloading between saves, produces deterministic bytes") {
    withDirectory { directory =>
      value(DataWriter.saveLeague(played, directory))
      val before = snapshot(directory)
      value(DataWriter.saveLeague(loaded(directory), directory))
      unchanged(directory, before)
      assertEquals(children(directory), files.toSet)
    }
  }

  test("all loaders use the supplied directory, and staff never falls back to users.csv") {
    withDirectory { directory =>
      value(DataWriter.saveLeague(played, directory))
      assertEquals(value(DataLoader.loadPlayers(directory)).validRecords.size, 2)
      assertEquals(value(DataLoader.loadTeams(directory)).validRecords.size, 2)
      assertEquals(value(DataLoader.loadFixtures(directory)).validRecords.size, 1)
      assertEquals(value(DataLoader.loadResults(directory)).validRecords.size, 1)
      assertEquals(value(DataLoader.loadUsers(directory)).validRecords.size, 3)
      assertEquals(value(DataLoader.loadEvents(directory)).validRecords.size, 3)
      Files.copy(directory.resolve("staff.csv"), directory.resolve("users.csv"))
      Files.delete(directory.resolve("staff.csv"))
      assert(DataLoader.loadUsers(directory).isLeft)
    }
  }

  test("missing required files return typed read errors without modifying anything") {
    withDirectory { directory =>
      assert(DataLoader.loadLeague(directory).left.exists(_.isInstanceOf[LeagueError.FileReadError]))
      files.foreach { missing =>
        value(DataWriter.saveLeague(base, directory))
        Files.delete(directory.resolve(missing))
        val before = snapshot(directory, files.filterNot(_ == missing))
        val failure = DataLoader.loadLeague(directory)
        assert(failure.left.exists {
          case LeagueError.FileReadError(path, _) => path.endsWith(missing)
          case _ => false
        })
        unchanged(directory, before)
      }
    }
  }

  test("six empty files load and save as an empty league, with no artificial header or blank row") {
    withDirectory { directory =>
      files.foreach(name => Files.createFile(directory.resolve(name)))
      val empty = loaded(directory)
      assertEquals(empty.players.size + empty.teams.size + empty.fixtures.size + empty.users.size, 0)
      assert(empty.results.isEmpty && empty.events.isEmpty)
      value(DataWriter.saveLeague(empty, directory))
      assert(files.forall(name => Files.size(directory.resolve(name)) == 0L))
    }
  }

  test("invalid rows are collected while a partial load cannot be saved through the overload") {
    withDirectory { directory =>
      value(DataWriter.saveLeague(base, directory))
      Files.writeString(directory.resolve("players.csv"), "P0003,T01,,2000-01-01,Forward,9\nshort,row\n",
        UTF_8, StandardOpenOption.APPEND)
      val partial = value(DataLoader.loadLeague(directory))
      assertEquals(partial.league.players.size, 2)
      assertEquals(partial.errors.size, 2)
      val before = snapshot(directory)
      assert(DataWriter.saveLeague(partial, directory).left.exists(_.isInstanceOf[LeagueError.InvalidOperation]))
      unchanged(directory, before)
      assertEquals(children(directory), files.toSet)
    }
  }

  test("an error-free load result can be saved through the overload") {
    withDirectory { directory =>
      value(DataWriter.saveLeague(LeagueLoadResult(base, Nil), directory))
      sameLeague(loaded(directory), base)
    }
  }

  test("field counts and blank required fields are rejected before indexing") {
    val rows: List[(String, String => Either[LeagueError, Any])] = List(
      "T01,Home Town,Park,1900" -> CsvParser.parseTeam,
      "P0001,T01,Alex Lee,2000-01-01,Forward,7" -> CsvParser.parsePlayer,
      "F001,1,2026-09-05T15:00,T01,T02,R001,Scheduled" -> CsvParser.parseFixture,
      "F001,0,0,R001,2026-09-05T17:00" -> CsvParser.parseResult,
      "F001,1,T01,P0001,Goal" -> CsvParser.parseMatchEvent)
    rows.foreach { case (row, parse) =>
      assert(parse("").isLeft)
      assert(parse(row + ",extra").isLeft)
      val fields = CsvParser.splitLine(row)
      fields.indices.foreach { index =>
        List("", "   ").foreach(blank => assert(parse(fields.updated(index, blank).mkString(",")).isLeft))
      }
    }
    assert(CsvParser.parseUser("A001,Test User,Administrator,").isLeft)
    assert(CsvParser.parseUser("A001,Test User,Administrator,,").isLeft)
    assert(CsvParser.parseUser("A001,,Administrator,,hash").isLeft)
    assert(CsvParser.parseUser(",Test User,Administrator,,hash").isLeft)
    assert(CsvParser.parseUser("M001,Test User,TeamManager,   ,hash").isLeft)
    assert(CsvParser.parseUser("A001,Test User,Administrator,,hash\nother").isLeft)
    assertEquals(CsvParser.parseRole("Administrator"), Right(Role.Admin))
    assertEquals(CsvParser.parseRole("TeamManager"), Right(Role.Manager))
    assertEquals(CsvParser.parseRole("Admin"), Right(Role.Admin))
    assertEquals(CsvParser.parseRole("Manager"), Right(Role.Manager))
  }

  test("unsafe fields and inconsistent map keys never reach disk") {
    withDirectory { directory =>
      value(DataWriter.saveLeague(base, directory))
      val before = snapshot(directory)
      List("", "Bad,Club", "Bad\nClub", "Bad\rClub").foreach { name =>
        val invalid = base.copy(teams = base.teams.updated(home.id, home.copy(name = name)))
        assert(DataWriter.saveLeague(invalid, directory).isLeft)
        unchanged(directory, before)
      }
      val badKeys = base.copy(players = Map(PlayerId("P9999") -> base.players(PlayerId("P0001"))))
      assert(DataWriter.saveLeague(badKeys, directory).isLeft)
      unchanged(directory, before)
    }
  }

  test("writer revalidates League.fromRecords, including score totals and duplicate shirt numbers") {
    withDirectory { directory =>
      value(DataWriter.saveLeague(played, directory))
      val before = snapshot(directory)
      val wrongScore = value(Result.create(fixtureId, 99, 0, referee, kickoff.plusHours(2)))
      assert(DataWriter.saveLeague(played.copy(results = Map(fixtureId -> wrongScore)), directory)
        .left.exists(_ == LeagueError.ScoreMismatch(fixtureId)))
      val duplicateShirt = value(Player.create(PlayerId("P0003"), home.id, "New Player",
        LocalDate.of(2000, 1, 1), Position.Forward, 7))
      assert(DataWriter.saveLeague(played.copy(players = played.players.updated(duplicateShirt.playerId, duplicateShirt)), directory)
        .left.exists(_.isInstanceOf[LeagueError.DuplicateShirtNumber]))
      unchanged(directory, before)
    }
  }

  test("preflight path-shape failures preserve every other file and non-owned data") {
    files.foreach { blocked =>
      withDirectory { directory =>
        value(DataWriter.saveLeague(base, directory))
        Files.delete(directory.resolve(blocked))
        Files.createDirectory(directory.resolve(blocked))
        Files.writeString(directory.resolve(blocked).resolve("keep.txt"), "keep", UTF_8)
        Files.createDirectory(directory.resolve(".league-save-unrelated"))
        val before = snapshot(directory, files.filterNot(_ == blocked))
        assert(DataWriter.saveLeague(played, directory).left.exists(_.isInstanceOf[LeagueError.FileWriteError]))
        unchanged(directory, before)
        assertEquals(Files.readString(directory.resolve(blocked).resolve("keep.txt"), UTF_8), "keep")
        assertEquals(children(directory), files.toSet + ".league-save-unrelated")
      }
    }
  }

  test("a file in place of the data directory is not replaced or erased") {
    withDirectory { directory =>
      val destination = directory.resolve("not-a-directory")
      Files.writeString(destination, "keep", UTF_8)
      assert(DataWriter.saveLeague(base, destination).isLeft)
      assertEquals(Files.readString(destination, UTF_8), "keep")
      assert(DataWriter.saveLeague(base, directory.resolve("missing")).isLeft)
      assertEquals(children(directory), Set("not-a-directory"))
    }
  }

  test("registration and result recording survive saving and reloading all affected files") {
    withDirectory { directory =>
      value(DataWriter.saveLeague(base, directory))
      val registered = value(loaded(directory).registerPlayer(manager, home.id, "New Player",
        LocalDate.of(2000, 1, 1), Position.Midfielder, 9, LocalDate.of(2026, 11, 1)))
      value(DataWriter.saveLeague(registered, directory))
      val reloaded = loaded(directory)
      sameLeague(reloaded, registered)
      assert(reloaded.players.contains(PlayerId("P0003")))
      val event = value(MatchEvent.create(fixtureId, 45, home.id, PlayerId("P0003"), EventType.Goal))
      val recorded = value(reloaded.recordResult(referee, fixtureId, 1, 0, List(event), kickoff.plusHours(2)))
      value(DataWriter.saveLeague(recorded, directory))
      sameLeague(loaded(directory), recorded)
      assertEquals(loaded(directory).findFixture(fixtureId).map(_.status), Some(FixtureStatus.Played))
      assertEquals(loaded(directory).findResult(fixtureId).map(_.homeGoals), Some(1))
      assertEquals(loaded(directory).findEvents(fixtureId), List(event))
    }
  }

  test("season archive copies exact on-disk bytes and never clobbers an existing destination") {
    withDirectory { directory =>
      value(DataWriter.saveLeague(played, directory))
      val oldSeason = snapshot(directory, seasonFiles)
      val root = directory.resolve("archive")
      val archive = value(DataWriter.saveNewSeason(base, directory, root, "2026-27"))
      assertEquals(archive, root.resolve("2026-27"))
      assertEquals(children(archive), seasonFiles.toSet)
      unchanged(archive, oldSeason)
      sameLeague(loaded(directory), base)
      val current = snapshot(directory)
      assert(DataWriter.saveNewSeason(played, directory, root, "2026-27").isLeft)
      unchanged(directory, current)
      unchanged(archive, oldSeason)
    }
  }

  test("unsafe season names cannot create nested paths or modify source files") {
    withDirectory { directory =>
      value(DataWriter.saveLeague(played, directory))
      val before = snapshot(directory)
      val root = directory.resolve("archive")
      List("", "..", "../2026-27", "2026-27/child", "2026-27\\child", "/2026-27",
        "2026-2027", " 2026-27", "2026-27\n", null).foreach { name =>
        assert(DataWriter.saveNewSeason(base, directory, root, name).left.exists(_.isInstanceOf[LeagueError.InvalidInput]))
        unchanged(directory, before)
      }
      assert(!Files.exists(root))
    }
  }

  test("missing archive sources and a blocked archive root do not damage current data") {
    withDirectory { directory =>
      value(DataWriter.saveLeague(played, directory))
      val before = snapshot(directory)
      val root = directory.resolve("archive")
      Files.writeString(root, "keep", UTF_8)
      assert(DataWriter.saveNewSeason(base, directory, root, "2026-27").isLeft)
      unchanged(directory, before)
      assertEquals(Files.readString(root, UTF_8), "keep")
      Files.delete(root)
      Files.delete(directory.resolve("results.csv"))
      assert(DataWriter.saveNewSeason(base, directory, root, "2026-27").isLeft)
      unchanged(directory, before - "results.csv")
      assert(!Files.exists(root.resolve("2026-27")))
    }
  }

  test("failed season save removes only its new archive and permits a later retry") {
    withDirectory { directory =>
      value(DataWriter.saveLeague(played, directory))
      val before = snapshot(directory)
      val blocked = directory.resolve("teams.csv")
      Files.delete(blocked)
      Files.createDirectory(blocked)
      Files.writeString(blocked.resolve("keep.txt"), "keep", UTF_8)
      val root = directory.resolve("archive")
      Files.createDirectory(root)
      Files.writeString(root.resolve("unrelated.txt"), "keep archive data", UTF_8)
      assert(DataWriter.saveNewSeason(base, directory, root, "2026-27").isLeft)
      unchanged(directory, before - "teams.csv")
      assertEquals(children(root), Set("unrelated.txt"))
      assertEquals(Files.readString(blocked.resolve("keep.txt"), UTF_8), "keep")
      Files.delete(blocked.resolve("keep.txt"))
      Files.delete(blocked)
      Files.write(blocked, before("teams.csv").toArray)
      value(DataWriter.saveNewSeason(base, directory, root, "2026-27"))
      sameLeague(loaded(directory), base)
      unchanged(root.resolve("2026-27"), before.filter { case (name, _) => seasonFiles.contains(name) })
    }
  }

  test("a generated next season reloads with ninety scheduled fixtures and no old results or events") {
    withDirectory { directory =>
      files.foreach(name => Files.copy(Paths.get("data").resolve(name), directory.resolve(name)))
      val original = loaded(directory)
      val before = snapshot(directory, seasonFiles)
      val next = value(original.startNewSeason(admin, LocalDate.of(2027, 9, 4)))
      val archive = value(DataWriter.saveNewSeason(next, directory, directory.resolve("archive"), "2026-27"))
      val reloaded = loaded(directory)
      sameLeague(reloaded, next)
      assertEquals(reloaded.fixtures.size, 90)
      assert(reloaded.fixtures.values.forall(_.status == FixtureStatus.Scheduled))
      assert(reloaded.results.isEmpty && reloaded.events.isEmpty)
      assertEquals(reloaded.players.size, 160)
      unchanged(archive, before)
      assertEquals(original.results.size, 45)
      assert(!Files.exists(directory.resolve("users.csv")))
    }
  }
}
