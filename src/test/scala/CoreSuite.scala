import java.time.{LocalDate, LocalDateTime}
import calculation.{GoalStatistics, LeagueTable, TeamForm}
import core.League
import model.{Fixture as MatchFixture, *}
import validation.LeagueError

class CoreSuite extends munit.FunSuite:
  private val today = LocalDate.of(2026, 11, 1)
  private val birthday = LocalDate.of(2000, 2, 29)
  private val kickoff = LocalDateTime.of(2026, 9, 5, 15, 0)
  private val home = Team(TeamId("T01"), "Home Town", "Home Park", 1900)
  private val away = Team(TeamId("T02"), "Away Town", "Away Park", 1901)
  private val outside = Team(TeamId("T03"), "Outside Town", "Outside Park", 1902)
  private val adminId = UserId("A001")
  private val managerId = UserId("M001")
  private val otherManagerId = UserId("M002")
  private val refereeId = UserId("R001")
  private val otherRefereeId = UserId("R002")

  private def value[A](result: Either[LeagueError, A]): A =
    result.fold(error => fail(s"Expected success, received $error"), identity)

  private def error[A](result: Either[LeagueError, A]): LeagueError =
    result.fold(identity, _ => fail("Expected a validation failure"))

  private def denied[A](result: Either[LeagueError, A]): Unit =
    assert(error(result).isInstanceOf[LeagueError.PermissionDenied])

  private def player(id: String, team: TeamId, number: Int, name: String = "Test Player"): Player =
    value(Player.create(PlayerId(id), team, name, birthday, Position.Forward, number))

  private def fixture(
    id: String = "F001", round: Int = 1, homeId: TeamId = home.id, awayId: TeamId = away.id,
    referee: UserId = refereeId, status: FixtureStatus = FixtureStatus.Scheduled
  ): MatchFixture =
    value(MatchFixture.create(FixtureId(id), round, kickoff.plusWeeks(round - 1), homeId, awayId, referee, status))

  private def result(f: MatchFixture, homeGoals: Int = 0, awayGoals: Int = 0, referee: UserId = refereeId): Result =
    value(Result.create(f.id, homeGoals, awayGoals, referee, f.kickOff.plusMinutes(1)))

  private def event(
    p: Player, kind: EventType = EventType.Goal, minute: Int = 1, id: FixtureId = FixtureId("F001")
  ): MatchEvent =
    value(MatchEvent.create(id, minute, p.teamId, p.playerId, kind))

  private val homePlayer = player("P0001", home.id, 7, "Aoife O’Neill")
  private val awayPlayer = player("P0160", away.id, 7, "Jean-Luc Martin")
  private val outsidePlayer = player("P0020", outside.id, 7, "Wei Li")
  private val teamList = List(home, away, outside)
  private val playerList = List(homePlayer, awayPlayer, outsidePlayer)
  private val userList = List(
    value(User.create(adminId, "Admin User", Role.Admin, None, "hash,with,commas")),
    value(User.create(managerId, "Home Manager", Role.Manager, Some(home.id), "hash")),
    value(User.create(otherManagerId, "Away Manager", Role.Manager, Some(away.id), "hash")),
    value(User.create(refereeId, "First Referee", Role.Referee, None, "hash")),
    value(User.create(otherRefereeId, "Second Referee", Role.Referee, None, "hash"))
  )
  private val scheduled = fixture()

  private def records(
    ps: List[Player] = playerList, ts: List[Team] = teamList,
    fs: List[MatchFixture] = List(scheduled), us: List[User] = userList,
    rs: List[Result] = Nil, es: List[MatchEvent] = Nil
  ): Either[LeagueError, League] = League.fromRecords(ps, ts, fs, us, rs, es)

  private def base: League = value(records())

  private def reload(league: League): Either[LeagueError, League] =
    League.fromRecords(league.players.values.toList, league.teams.values.toList,
      league.fixtures.values.toList, league.users.values.toList, league.results.values.toList, league.allEvents)

  private def register(league: League, number: Int = 9): Either[LeagueError, League] =
    league.registerPlayer(managerId, home.id, "New Player", birthday, Position.Defender, number, today)

  private def record(
    league: League, hg: Int = 0, ag: Int = 0, events: List[MatchEvent] = Nil,
    actor: UserId = refereeId, id: FixtureId = scheduled.id, at: LocalDateTime = kickoff.plusMinutes(1)
  ): Either[LeagueError, League] = league.recordResult(actor, id, hg, ag, events, at)

  test("league score queries reuse event calculation and report unknown fixtures as None") {
    val updated = value(record(base, hg = 1, events = List(event(awayPlayer, EventType.OwnGoal))))
    assertEquals(updated.scoreFromEvents(scheduled.id), Some((1, 0)))
    assertEquals(base.scoreFromEvents(scheduled.id), Some((0, 0)))
    assertEquals(updated.scoreFromEvents(FixtureId("F999")), None)
  }

  test("registration creates the next global padded ID without changing the original league") {
    val original = base
    val updated = value(register(original))
    val added = updated.players(PlayerId("P0161"))
    assertEquals(added.teamId, home.id)
    assertEquals(added.shirtNumber, 9)
    assertEquals(updated.players.size, original.players.size + 1)
    assertEquals(updated.copy(players = original.players), original)
    assertEquals(original.players, playerList.map(p => p.playerId -> p).toMap)
    assertEquals(value(register(updated, 10)).players.keySet -- updated.players.keySet, Set(PlayerId("P0162")))
    assertEquals(value(reload(updated)), updated)
  }

  test("IDs start at P0001 and use numeric maximum rather than lexical order or count") {
    val empty = value(records(ps = Nil))
    assert(value(register(empty)).players.contains(PlayerId("P0001")))
    val sparse = value(records(ps = List(player("P9", home.id, 1), player("P10", away.id, 1))))
    assert(value(register(sparse)).players.contains(PlayerId("P0011")))
    val large = value(records(ps = List(player("P99999999999999999999", home.id, 1))))
    assert(value(register(large)).players.contains(PlayerId("P100000000000000000000")))
  }

  test("only a manager can register players and only for their own team") {
    val league = base
    List(adminId, refereeId, otherRefereeId).foreach { actor =>
      denied(league.registerPlayer(actor, home.id, "New Player", birthday, Position.Forward, 9, today))
    }
    denied(league.registerPlayer(otherManagerId, home.id, "New Player", birthday, Position.Forward, 9, today))
    assertEquals(error(league.registerPlayer(UserId("M999"), home.id, "New Player", birthday,
      Position.Forward, 9, today)), LeagueError.UnknownId("User"))
    assertEquals(error(league.registerPlayer(managerId, TeamId("T99"), "New Player", birthday,
      Position.Forward, 9, today)), LeagueError.UnknownId("Team"))
  }

  test("squads accept a 25th player but reject a 26th and duplicate shirts") {
    val squad = (1 to 24).map(n => player(f"P$n%04d", home.id, n)).toList
    val league = value(records(ps = squad :+ awayPlayer))
    val full = value(register(league, 25))
    assertEquals(full.playersByTeam(home.id).size, 25)
    assertEquals(error(register(full, 26)), LeagueError.SquadFull(home.id))
    assertEquals(error(register(base, 7)), LeagueError.DuplicateShirtNumber(home.id, 7))
    assertEquals(value(records()).playersByTeam(away.id).head.shirtNumber, 7)
    assertEquals(league.playersByTeam(home.id).size, 24)
  }

  test("registration checks CSV-safe real names, shirts, supplied birth dates and null fields") {
    val league = base
    List("", "  ", "Ada,Lovelace", "Ada\nLovelace", "Ada\rLovelace", "Ada\tLovelace", "Ada\u0000Lovelace",
      "Ada\u2028Lovelace", "12345", null).foreach { name =>
      assert(league.registerPlayer(managerId, home.id, name, birthday, Position.Forward, 9, today).isLeft)
    }
    List("Élodie O'Connor", "Anne-Marie Li", "Li Wei", "J. O’Neill").foreach { name =>
      assert(league.registerPlayer(managerId, home.id, name, birthday, Position.Forward, 9, today).isRight)
    }
    List(today.plusDays(1), LocalDate.of(0, 1, 1), null).foreach { dob =>
      assert(league.registerPlayer(managerId, home.id, "New Player", dob, Position.Forward, 9, today).isLeft)
    }
    assert(league.registerPlayer(managerId, home.id, "New Player", today, Position.Forward, 9, today).isRight)
    assert(league.registerPlayer(managerId, home.id, "New Player", birthday, Position.Forward, 9, null).isLeft)
    assert(league.registerPlayer(managerId, home.id, "New Player", birthday, null, 9, today).isLeft)
    List(0, 100).foreach(n => assertEquals(error(register(league, n)), LeagueError.InvalidPlayerNumber(n)))
    List(1, 99).foreach(n => assert(register(league, n).isRight))
  }

  test("role-scoped queries check roles and return only assigned fixtures in deterministic order") {
    val later = fixture("F003", 3)
    val other = fixture("F002", 2, referee = otherRefereeId)
    val league = value(records(fs = List(later, other, scheduled)))
    assertEquals(league.managerTeam(managerId), Right(home.id))
    assertEquals(league.managerTeam(otherManagerId), Right(away.id))
    assertEquals(league.refereeFixtures(refereeId), Right(List(scheduled, later)))
    assertEquals(league.refereeFixtures(otherRefereeId), Right(List(other)))
    denied(league.managerTeam(adminId))
    denied(league.managerTeam(refereeId))
    denied(league.refereeFixtures(managerId))
    denied(league.refereeFixtures(adminId))
    assertEquals(error(league.managerTeam(UserId("M999"))), LeagueError.UnknownId("User"))
    assertEquals(error(league.refereeFixtures(UserId("R999"))), LeagueError.UnknownId("User"))
  }

  test("recording goals, penalties and own goals updates all three maps atomically") {
    val original = base
    val events = List(event(homePlayer), event(homePlayer, EventType.PenaltyGoal, 90), event(homePlayer, EventType.OwnGoal, 35))
    val updated = value(record(original, 2, 1, events))
    assertEquals(updated.findFixture(scheduled.id).map(_.status), Some(FixtureStatus.Played))
    assertEquals(updated.findResult(scheduled.id), Some(result(scheduled, 2, 1)))
    assertEquals(updated.findEvents(scheduled.id), events)
    assertEquals(updated.playerGoals(homePlayer.playerId), 2)
    assertEquals(updated.playerGoals(awayPlayer.playerId), 0)
    assertEquals(updated.topScorers, List(ScorerEntry(homePlayer, 2)))
    assertEquals(updated.copy(fixtures = original.fixtures, results = original.results, events = original.events), original)
    assertEquals(original.fixtures(scheduled.id).status, FixtureStatus.Scheduled)
    assert(original.results.isEmpty && original.events.isEmpty)
    assertEquals(value(reload(updated)), updated)
  }

  test("own goals from either side credit the opposition and never the player's tally") {
    val events = List(event(homePlayer, EventType.OwnGoal), event(awayPlayer, EventType.OwnGoal, 90),
      event(awayPlayer, EventType.PenaltyGoal, 50))
    val updated = value(record(base, 1, 2, events))
    assertEquals(GoalStatistics.scoreFromEvents(scheduled, events), (1, 2))
    assertEquals(updated.playerGoals(homePlayer.playerId), 0)
    assertEquals(updated.playerGoals(awayPlayer.playerId), 1)
    assertEquals(updated.topScorers, List(ScorerEntry(awayPlayer, 1)))
  }

  test("result recording requires the assigned referee, an existing fixture, and no prior result") {
    List(adminId, managerId, otherManagerId, otherRefereeId).foreach(actor => denied(record(base, actor = actor)))
    assertEquals(error(record(base, actor = UserId("R999"))), LeagueError.UnknownId("User"))
    assertEquals(error(record(base, id = FixtureId("F999"))), LeagueError.UnknownId("Fixture"))
    assert(record(base, id = FixtureId("bad")).isLeft)
    val played = value(record(base))
    assert(error(record(played)).isInstanceOf[LeagueError.InvalidOperation])
    val alreadyStored = base.copy(results = played.results)
    assert(error(record(alreadyStored)).isInstanceOf[LeagueError.InvalidOperation])
    assertEquals(played.results.size, 1)
  }

  test("kickoff must be strictly earlier, but recording does not wait for 90 minutes") {
    List(kickoff.minusSeconds(1), kickoff).foreach { time =>
      assert(error(record(base, at = time)).isInstanceOf[LeagueError.InvalidOperation])
    }
    assert(record(base, at = kickoff.plusSeconds(1)).isRight)
    assert(record(base, at = kickoff.plusYears(1)).isRight)
    assert(record(base, at = null).isLeft)
  }

  test("scores are nonnegative and exactly match all events, including a goalless draw") {
    assertEquals(error(record(base, -1, 0)), LeagueError.InvalidScore(-1, 0))
    assertEquals(error(record(base, 0, -1)), LeagueError.InvalidScore(0, -1))
    assertEquals(error(record(base, 1, 0)), LeagueError.ScoreMismatch(scheduled.id))
    assertEquals(error(record(base, 0, 0, List(event(homePlayer)))), LeagueError.ScoreMismatch(scheduled.id))
    val draw = value(record(base))
    assertEquals(draw.leagueTable.find(_.team.id == home.id).map(_.stats), Some(TeamStats(drawn = 1)))
    assertEquals(draw.teamForm(home.id), List(MatchOutcome.Draw))
    assertEquals(value(reload(draw)).results, draw.results)
    assert(base.results.isEmpty && base.events.isEmpty)
  }

  test("event fixture, player, membership and match-team references must all be valid") {
    val wrongFixture = event(homePlayer, id = FixtureId("F002"))
    val missingPlayer = value(MatchEvent.create(scheduled.id, 1, home.id, PlayerId("P9999"), EventType.Goal))
    val wrongMembership = value(MatchEvent.create(scheduled.id, 1, away.id, homePlayer.playerId, EventType.Goal))
    val outsider = event(outsidePlayer)
    List(wrongFixture, missingPlayer, wrongMembership, outsider).foreach { invalid =>
      assert(record(base, 1, 0, List(invalid)).isLeft)
    }
    assert(record(base, events = null).isLeft)
    assert(record(base, events = List(null)).isLeft)
    List(0, 91).foreach { minute =>
      assertEquals(error(MatchEvent.create(scheduled.id, minute, home.id, homePlayer.playerId, EventType.Goal)),
        LeagueError.InvalidMinute(minute))
    }
    assert(base.results.isEmpty && base.fixtures(scheduled.id).status == FixtureStatus.Scheduled)
  }

  test("smart constructors reject malformed IDs and missing primitive domain values") {
    List("", "P", "P-1", "P1x", " P1", "P0000", "P1,2", null).foreach { id =>
      assert(Player.create(PlayerId(id), home.id, "Test Player", birthday, Position.Forward, 9).isLeft)
    }
    assert(Player.create(null, home.id, "Test Player", birthday, Position.Forward, 9).isLeft)
    assert(Player.create(homePlayer.playerId, TeamId("bad"), "Test Player", birthday, Position.Forward, 9).isLeft)
    assert(Team.create(TeamId(""), "Club", "Park", 1900).isLeft)
    assert(Team.create(home.id, "", "Park", 1900).isLeft)
    assert(Team.create(home.id, "Club", "Park", 0).isLeft)
    assert(MatchFixture.create(FixtureId(""), 1, kickoff, home.id, away.id, refereeId, FixtureStatus.Scheduled).isLeft)
    assert(MatchFixture.create(scheduled.id, 1, null, home.id, away.id, refereeId, FixtureStatus.Scheduled).isLeft)
    assert(MatchFixture.create(scheduled.id, 1, kickoff, home.id, away.id, refereeId, null).isLeft)
    assertEquals(error(MatchFixture.create(scheduled.id, 1, kickoff, home.id, home.id, refereeId, FixtureStatus.Scheduled)),
      LeagueError.SameTeam(home.id))
    List(0, 19).foreach { round =>
      assertEquals(error(MatchFixture.create(scheduled.id, round, kickoff, home.id, away.id, refereeId, FixtureStatus.Scheduled)),
        LeagueError.InvalidRound(round))
    }
    assert(Result.create(scheduled.id, 0, 0, UserId(""), kickoff).isLeft)
    assert(Result.create(scheduled.id, 0, 0, refereeId, null).isLeft)
    assert(MatchEvent.create(scheduled.id, 1, home.id, homePlayer.playerId, null).isLeft)
    assert(User.create(UserId(""), "Test User", Role.Referee, None, "hash").isLeft)
    assert(User.create(refereeId, "Test User", null, None, "hash").isLeft)
    assert(User.create(refereeId, "Test User", Role.Referee, null, "hash").isLeft)
    assert(User.create(refereeId, "Test User", Role.Referee, None, "hash\nother").isLeft)
    assert(base.managerTeam(null).isLeft)
    assert(base.refereeFixtures(UserId("bad")).isLeft)
  }

  test("user constructors keep the existing role/team invariant") {
    assert(User.create(managerId, "Test User", Role.Manager, None, "hash").isLeft)
    assert(User.create(refereeId, "Test User", Role.Referee, Some(home.id), "hash").isLeft)
    assert(User.create(adminId, "Test User", Role.Admin, Some(home.id), "hash").isLeft)
    assert(User.create(managerId, "Test User", Role.Manager, Some(home.id), "hash,with,commas").isRight)
  }

  test("fromRecords rejects duplicate identifiers for every identified entity") {
    assertEquals(error(records(ps = homePlayer :: playerList)), LeagueError.DuplicateId("Player"))
    assertEquals(error(records(ts = home :: teamList)), LeagueError.DuplicateId("Team"))
    assertEquals(error(records(fs = List(scheduled, scheduled))), LeagueError.DuplicateId("Fixture"))
    assertEquals(error(records(us = userList.head :: userList)), LeagueError.DuplicateId("User"))
    assertEquals(error(records(rs = List(result(scheduled), result(scheduled)))), LeagueError.DuplicateId("Result"))
  }

  test("fromRecords rejects invalid team fields, missing records, and foreign references") {
    assert(records(ts = Team(TeamId(""), "Bad Club", "Park", 1900) :: teamList).isLeft)
    assert(records(ps = null).isLeft)
    assert(records(ps = List(null)).isLeft)
    assert(records(ps = List(player("P0002", TeamId("T99"), 1))).isLeft)
    val missingManagerTeam = value(User.create(UserId("M003"), "Other Manager", Role.Manager, Some(TeamId("T99")), "hash"))
    assert(records(us = missingManagerTeam :: userList).isLeft)
    assert(records(fs = List(fixture(homeId = TeamId("T99")))).isLeft)
    assert(records(fs = List(fixture(referee = UserId("R999")))).isLeft)
    assert(records(rs = List(result(fixture("F999")))).isLeft)
    assert(records(es = List(event(homePlayer, id = FixtureId("F999")))).isLeft)
    val unknownScorer = player("P9999", home.id, 1)
    assert(records(es = List(event(unknownScorer))).isLeft)
  }

  test("fromRecords validates squad sizes and shirt uniqueness without rejecting other teams' shirts") {
    val duplicateShirt = player("P0002", home.id, 7)
    assertEquals(error(records(ps = duplicateShirt :: playerList)), LeagueError.DuplicateShirtNumber(home.id, 7))
    val oversized = (1 to 26).map(n => player(f"P$n%04d", home.id, n)).toList
    assertEquals(error(records(ps = oversized)), LeagueError.SquadFull(home.id))
    assert(records(ps = oversized.take(25)).isRight)
    assert(records().isRight)
  }

  test("fromRecords preserves referee-role, fixture-status and result-referee validation") {
    assertEquals(error(records(fs = List(fixture(referee = managerId)))), LeagueError.InvalidRefereeRole(scheduled.id))
    val played = fixture(status = FixtureStatus.Played)
    assertEquals(error(records(fs = List(played))), LeagueError.InconsistentFixtureStatus(scheduled.id))
    assertEquals(error(records(rs = List(result(scheduled)))), LeagueError.InconsistentFixtureStatus(scheduled.id))
    assertEquals(error(records(fs = List(played), rs = List(result(played, referee = otherRefereeId)))),
      LeagueError.InconsistentResultReferee(scheduled.id))
    assertEquals(error(records(es = List(event(homePlayer)))), LeagueError.InconsistentMatchEvent(scheduled.id))
  }

  test("fromRecords enforces event membership, score consistency, empty draws and recording time") {
    val played = fixture(status = FixtureStatus.Played)
    assertEquals(error(records(fs = List(played), rs = List(result(played, 1, 0)))), LeagueError.ScoreMismatch(played.id))
    assertEquals(error(records(fs = List(played), rs = List(result(played)), es = List(event(homePlayer)))),
      LeagueError.ScoreMismatch(played.id))
    assertEquals(error(records(fs = List(played), rs = List(result(played, 1, 0)), es = List(event(outsidePlayer)))),
      LeagueError.InconsistentMatchEvent(played.id))
    assert(records(fs = List(played), rs = List(result(played))).isRight)
    val tooEarly = value(Result.create(played.id, 0, 0, refereeId, kickoff))
    assert(error(records(fs = List(played), rs = List(tooEarly))).isInstanceOf[LeagueError.InvalidOperation])
    assert(records(fs = List(played), rs = List(result(played, 0, 1)), es = List(event(homePlayer, EventType.OwnGoal))).isRight)
  }

  test("team statistics count wins, draws and losses separately and ignore scheduled home results") {
    val fs = (1 to 3).map(n => fixture(s"F00$n", n, status = FixtureStatus.Played)).toList
    val rs = List(result(fs(0), 2, 0), result(fs(1), 1, 1), result(fs(2), 0, 3))
    val future = fixture("F004", 4)
    val results = (result(future, 99, 0) :: rs).map(r => r.id -> r).toMap
    assertEquals(LeagueTable.teamStatistics(home.id, future :: fs, results), TeamStats(1, 1, 1, 3, 4))
    assertEquals(LeagueTable.teamStatistics(away.id, future :: fs, results), TeamStats(1, 1, 1, 4, 3))
    assertEquals(LeagueTable.teamStatistics(outside.id, future :: fs, results), TeamStats())
  }

  test("form filters scheduled and missing results before taking the last five, oldest first") {
    val fs = (1 to 6).map(n => fixture(s"F00$n", n, status = FixtureStatus.Played)).toList
    val scores = List((1, 0), (0, 1), (0, 0), (2, 0), (0, 2), (3, 0))
    val rs = fs.zip(scores).map { case (f, (hg, ag)) => result(f, hg, ag) }
    val future = fixture("F007", 7)
    val missing = fixture("F008", 8, status = FixtureStatus.Played)
    val results = (result(future, 9, 0) :: rs).map(r => r.id -> r).toMap
    assertEquals(TeamForm.teamForm(home.id, missing :: future :: fs.reverse, results),
      List(MatchOutcome.Loss, MatchOutcome.Draw, MatchOutcome.Win, MatchOutcome.Loss, MatchOutcome.Win))
    assertEquals(TeamForm.teamForm(outside.id, fs, results), Nil)
    assertEquals(TeamForm.matchOutcome(outside.id, fs.head, rs.head), None)
  }

  test("scorer ties use names and then player IDs, regardless of map or event iteration order") {
    val players = List(player("P0003", home.id, 3, "Sam Lee"), player("P0002", home.id, 2, "Sam Lee"),
      player("P0004", home.id, 4, "Zoe Lee"), player("P0001", home.id, 1, "Amy Lee"))
    val events = players.map(p => event(p)) :+ event(players(2), EventType.PenaltyGoal)
    val expected = List("P0004", "P0001", "P0002", "P0003")
    List(players, players.reverse).foreach { ordered =>
      val scorers = GoalStatistics.topScorers(ordered.map(p => p.playerId -> p).toMap, events.reverse)
      assertEquals(scorers.map(_.player.playerId.value), expected)
    }
    assertEquals(GoalStatistics.playerGoals(PlayerId("P9999"), events), 0)
    assertEquals(GoalStatistics.topScorers(Map(homePlayer.playerId -> homePlayer), List(event(homePlayer, EventType.OwnGoal))), Nil)
  }

  test("multiway ties use head-to-head points across all tied teams before alphabetical order") {
    val zulu = home.copy(name = "Zulu")
    val alpha = away.copy(name = "Alpha")
    val bravo = outside.copy(name = "Bravo")
    val delta = Team(TeamId("T04"), "Delta", "Park", 1900)
    val teams = List(zulu, alpha, bravo, delta).map(t => t.id -> t).toMap
    val games = List(
      (zulu, alpha, 1, 0), (zulu, bravo, 1, 0), (alpha, bravo, 1, 0),
      (zulu, delta, 0, 1), (zulu, delta, 0, 1),
      (alpha, delta, 1, 0), (alpha, delta, 0, 1),
      (bravo, delta, 1, 0), (bravo, delta, 1, 0)
    )
    val pairs = games.zipWithIndex.map { case ((h, a, hg, ag), index) =>
      val f = fixture(s"F${index + 1}", index + 1, h.id, a.id, status = FixtureStatus.Played)
      f -> result(f, hg, ag)
    }
    val table = LeagueTable.leagueTable(teams, pairs.map(_._1).reverse, pairs.map(p => p._1.id -> p._2).toMap)
    val tied = table.filter(_.team.id != delta.id)
    assertEquals(tied.map(_.stats), List.fill(3)(TeamStats(2, 0, 2, 2, 2)))
    assertEquals(tied.map(_.team.name), List("Zulu", "Alpha", "Bravo"))

    val cycle = List((zulu, alpha), (alpha, bravo), (bravo, zulu)).zipWithIndex.map { case ((h, a), index) =>
      val f = fixture(s"F${index + 1}", index + 1, h.id, a.id, status = FixtureStatus.Played)
      f -> result(f, 1, 0)
    }
    val alphabetical = LeagueTable.leagueTable(teams - delta.id, cycle.map(_._1), cycle.map(p => p._1.id -> p._2).toMap)
    assertEquals(alphabetical.map(_.team.name), List("Alpha", "Bravo", "Zulu"))
  }

  test("a season without results has alphabetical zero rows, no scorers and empty forms") {
    val league = value(records(ps = Nil, fs = Nil))
    assertEquals(league.leagueTable.map(_.team.name), List("Away Town", "Home Town", "Outside Town"))
    assert(league.leagueTable.forall(_.stats == TeamStats()))
    assertEquals(league.topScorers, Nil)
    assertEquals(league.teamForm(home.id), Nil)
    assertEquals(league.playerGoals(homePlayer.playerId), 0)
    assertEquals(value(League.fromRecords(Nil, Nil, Nil, Nil, Nil, Nil)).leagueTable, Nil)
  }

  private lazy val suppliedLeague: League =
    val loaded = value(io.DataLoader.loadLeague())
    assertEquals(loaded.errors, Nil)
    loaded.league

  test("supplied CSV data matches every official table column and Glenarra's DWWWD form") {
    val expected = List(
      ("Inchbeg Harriers", 9, 6, 2, 1, 20, 11, 9, 20),
      ("Glenarra Town", 9, 6, 2, 1, 20, 11, 9, 20),
      ("Harbourside FC", 9, 4, 3, 2, 16, 19, -3, 15),
      ("Kilbrook City", 9, 4, 2, 3, 22, 19, 3, 14),
      ("Carrigvale Celtic", 9, 3, 3, 3, 15, 15, 0, 12),
      ("Elmwood Wanderers", 9, 2, 6, 1, 12, 12, 0, 12),
      ("Fernhill Albion", 9, 2, 4, 3, 8, 7, 1, 10),
      ("Ashford Rovers", 9, 2, 2, 5, 9, 11, -2, 8),
      ("Dunmore United", 9, 1, 4, 4, 13, 18, -5, 7),
      ("Bellmount Athletic", 9, 0, 2, 7, 9, 21, -12, 2)
    )
    val actual = suppliedLeague.leagueTable.map { entry =>
      val s = entry.stats
      (entry.team.name, s.played, s.won, s.drawn, s.lost, s.goalsFor, s.goalsAgainst, s.goalDifference, s.points)
    }
    assertEquals(actual, expected)
    assertEquals(suppliedLeague.teamForm(TeamId("T07")),
      List(MatchOutcome.Draw, MatchOutcome.Win, MatchOutcome.Win, MatchOutcome.Win, MatchOutcome.Draw))
    assertEquals(suppliedLeague.players.size, 160)
    assertEquals(suppliedLeague.results.size, 45)
    suppliedLeague.topScorers.foreach(entry => assertEquals(entry.score, suppliedLeague.playerGoals(entry.player.playerId)))
  }

  test("new seasons are admin-only, replace fixtures, clear results/events, and preserve all identities") {
    val original = suppliedLeague
    val saturday = LocalDate.of(2027, 9, 4)
    List(managerId, refereeId).foreach(actor => denied(original.startNewSeason(actor, saturday)))
    assertEquals(error(original.startNewSeason(UserId("A999"), saturday)), LeagueError.UnknownId("User"))
    assert(original.startNewSeason(adminId, null).isLeft)
    assert(original.startNewSeason(adminId, saturday.plusDays(1)).isLeft)
    val fresh = value(original.startNewSeason(adminId, saturday))
    assertEquals(fresh.players, original.players)
    assertEquals(fresh.teams, original.teams)
    assertEquals(fresh.users, original.users)
    assertEquals(fresh.fixtures.size, 90)
    assert(fresh.fixtures.values.forall(_.status == FixtureStatus.Scheduled))
    assertEquals(fresh.fixturesByRound(1).map(_.kickOff.toLocalDate).distinct, List(saturday))
    assert(fresh.results.isEmpty && fresh.events.isEmpty)
    assert(fresh.leagueTable.forall(_.stats == TeamStats()))
    assertEquals(fresh.topScorers, Nil)
    assertEquals(fresh.teamForm(TeamId("T07")), Nil)
    assertEquals(original.results.size, 45)
    assert(original.events.nonEmpty)
    assertEquals(value(reload(fresh)), fresh)
    val reordered = original.copy(
      teams = scala.collection.immutable.ListMap(original.teams.toList.reverse*),
      users = scala.collection.immutable.ListMap(original.users.toList.reverse*)
    )
    assertEquals(value(reordered.startNewSeason(adminId, saturday)).fixtures, fresh.fixtures)
  }
