import calculation.FixtureGenerator
import java.time.{DayOfWeek, LocalDate, LocalTime}
import java.time.temporal.TemporalAdjusters
import model.{Fixture, FixtureStatus, Role, Team, TeamId, User, UserId}
import validation.LeagueError

class FixtureGeneratorSuite extends munit.FunSuite:
  private def required[A](result: Either[LeagueError, A]): A =
    result.fold(error => fail(s"Unexpected error: $error"), identity)

  private def makeTeams(count: Int): List[Team] =
    List.tabulate(count): index =>
      Team(TeamId(s"T${index + 1}"), s"Team ${index + 1}", s"Ground ${index + 1}", 1900 + index)

  private def makeUser(index: Int, role: Role = Role.Referee): User =
    required(User.create(
      UserId(s"R$index"),
      "Test Referee",
      role,
      if role == Role.Manager then Some(TeamId("T1")) else None,
      "unused-test-hash"
    ))

  private def makeReferees(count: Int): List[User] =
    (1 to count).toList.map(index => makeUser(index))

  private val teams = makeTeams(10)
  private val referees = makeReferees(6)
  private val firstSaturday = LocalDate.of(2026, 1, 3)
  private val teamOrders = List(
    teams,
    teams.reverse,
    teams.drop(3) ++ teams.take(3),
    teams.zipWithIndex.sortBy { case (_, index) => (index * 3) % 10 }.map(_._1)
  )
  private val startDates = List(
    firstSaturday,
    LocalDate.of(2024, 2, 24),
    LocalDate.of(2025, 12, 27)
  )

  private lazy val schedules: List[(List[Team], LocalDate, List[model.Fixture])] =
    teamOrders.flatMap: order =>
      startDates.map: date =>
        (order, date, required(FixtureGenerator.generate(order, referees, date)))

  private lazy val refereeSchedules: List[(List[User], List[model.Fixture])] =
    List(5, 6, 7, 8, 9, 10, 11, 17, 18, 89, 90, 91, 100).flatMap: count =>
      val pool = makeReferees(count)
      List(pool, pool.reverse).map: orderedPool =>
        (orderedPool, required(FixtureGenerator.generate(teams, orderedPool, firstSaturday)))

  private def assertInvalidInput(result: Either[LeagueError, List[model.Fixture]]): Unit =
    result match
      case Left(LeagueError.InvalidInput(message)) => assert(message.nonEmpty)
      case other => fail(s"Expected InvalidInput, obtained $other")

  test("generates 90 fixtures in 18 ordered rounds of five") {
    schedules.foreach { case (_, _, fixtures) =>
      assertEquals(fixtures.size, 90)
      assertEquals(fixtures.groupBy(_.round).keySet, (1 to 18).toSet)
      assert(fixtures.groupBy(_.round).values.forall(_.size == 5))
      assertEquals(fixtures.map(_.round), (1 to 18).toList.flatMap(round => List.fill(5)(round)))
    }
  }

  test("every supplied team plays exactly once per round") {
    schedules.foreach { case (order, _, fixtures) =>
      fixtures.groupBy(_.round).values.foreach { round =>
        val appearances = round.flatMap(fixture => List(fixture.homeTeamId, fixture.awayTeamId))
        assertEquals(appearances.toSet, order.map(_.id).toSet)
        assertEquals(appearances.distinct.size, appearances.size)
      }
    }
  }

  test("no fixture pairs a team with itself") {
    schedules.foreach { case (_, _, fixtures) =>
      assert(fixtures.forall(fixture => fixture.homeTeamId != fixture.awayTeamId))
    }
  }

  test("every pair meets twice with opposite home and away teams") {
    schedules.foreach { case (order, _, fixtures) =>
      val ids = order.map(_.id)
      val expected = ids.flatMap(home => ids.filterNot(_ == home).map(away => (home, away))).toSet
      val actual = fixtures.groupBy(fixture => (fixture.homeTeamId, fixture.awayTeamId))
      assertEquals(actual.keySet, expected)
      assert(actual.values.forall(_.size == 1))
    }
  }

  test("each half contains every unordered pairing exactly once") {
    schedules.foreach { case (order, _, fixtures) =>
      val expected = order.map(_.id).combinations(2).map(_.toSet).toSet
      fixtures.groupBy(fixture => (fixture.round - 1) / 9).values.foreach { half =>
        val pairs = half.map(fixture => Set(fixture.homeTeamId, fixture.awayTeamId))
        assertEquals(pairs.toSet, expected)
        assertEquals(pairs.distinct.size, pairs.size)
      }
    }
  }

  test("rounds 10 to 18 mirror rounds 1 to 9 with home and away reversed") {
    schedules.foreach { case (_, _, fixtures) =>
      val rounds = fixtures.groupBy(_.round)
      (1 to 9).foreach { round =>
        val expected = rounds(round).map(fixture => (fixture.awayTeamId, fixture.homeTeamId))
        val actual = rounds(round + 9).map(fixture => (fixture.homeTeamId, fixture.awayTeamId))
        assertEquals(actual, expected)
      }
    }
  }

  test("no team has three consecutive home or away games within either half") {
    schedules.foreach { case (order, _, fixtures) =>
      fixtures.groupBy(fixture => (fixture.round - 1) / 9).values.foreach { half =>
        order.foreach { team =>
          val pattern = half.filter(f => f.homeTeamId == team.id || f.awayTeamId == team.id)
            .sortBy(_.round).map(_.homeTeamId == team.id)
          assertEquals(pattern.size, 9)
          pattern.sliding(3).foreach { window =>
            assert(window.distinct.size > 1, s"Three equal venues for ${team.id}: $pattern")
          }
        }
      }
    }
  }

  test("all kickoffs are Saturdays at 15:00 on successive weekly dates") {
    schedules.foreach { case (_, date, fixtures) =>
      fixtures.foreach { fixture =>
        assertEquals(fixture.kickOff.toLocalDate, date.plusDays((fixture.round - 1L) * 7))
        assertEquals(fixture.kickOff.getDayOfWeek, DayOfWeek.SATURDAY)
        assertEquals(fixture.kickOff.toLocalTime, LocalTime.of(15, 0))
      }
    }
  }

  test("fixture IDs are unique and ordered from F001 through F090") {
    schedules.foreach { case (_, _, fixtures) =>
      val ids = fixtures.map(_.id.value)
      assertEquals(ids.distinct.size, 90)
      assertEquals(ids, (1 to 90).toList.map(index => "F" + index.toString.reverse.padTo(3, '0').reverse))
      assertEquals(ids.head, "F001")
      assertEquals(ids.last, "F090")
    }
  }

  test("every fixture is Scheduled") {
    schedules.foreach { case (_, _, fixtures) =>
      assert(fixtures.forall(_.status == FixtureStatus.Scheduled))
    }
  }

  test("every fixture is assigned a supplied referee-role user") {
    refereeSchedules.foreach { case (pool, fixtures) =>
      val users = pool.map(user => user.id -> user).toMap
      fixtures.foreach { fixture =>
        assert(users.get(fixture.refereeId).exists(_.role == Role.Referee))
      }
    }
  }

  test("no referee officiates more than once in a round for any supported pool size") {
    refereeSchedules.foreach { case (_, fixtures) =>
      fixtures.groupBy(_.round).values.foreach { round =>
        assertEquals(round.map(_.refereeId).distinct.size, 5)
      }
    }
  }

  test("six referees each receive exactly 15 fixtures across team orders and start dates") {
    schedules.foreach { case (_, _, fixtures) =>
      referees.foreach { referee =>
        assertEquals(fixtures.count(_.refereeId == referee.id), 15)
      }
    }
  }

  test("referee workloads differ by at most one including unused referees in large pools") {
    refereeSchedules.foreach { case (pool, fixtures) =>
      val workloads = pool.map(referee => fixtures.count(_.refereeId == referee.id))
      assertEquals(workloads.sum, 90)
      assert(workloads.max - workloads.min <= 1, s"Unbalanced pool of ${pool.size}: $workloads")
    }
  }

  test("referee assignment rotates consecutive slots in the supplied order") {
    refereeSchedules.foreach { case (pool, fixtures) =>
      val expected = List.tabulate(90)(index => pool(index % pool.size).id)
      assertEquals(fixtures.map(_.refereeId), expected)
    }
  }

  test("generation is deterministic for repeated identical inputs") {
    schedules.foreach { case (order, date, fixtures) =>
      assertEquals(required(FixtureGenerator.generate(order, referees, date)), fixtures)
    }
    refereeSchedules.foreach { case (pool, fixtures) =>
      assertEquals(required(FixtureGenerator.generate(teams, pool, firstSaturday)), fixtures)
    }
  }

  List(0, 1, 9, 11, 12).foreach { count =>
    test(s"rejects a team count of $count") {
      assertInvalidInput(FixtureGenerator.generate(makeTeams(count), referees, firstSaturday))
    }
  }

  test("rejects duplicate team IDs even when team records differ") {
    val duplicateTeams = teams.updated(9, teams.last.copy(id = teams.head.id))
    assertEquals(duplicateTeams.distinct.size, 10)
    assertEquals(
      FixtureGenerator.generate(duplicateTeams, referees, firstSaturday).left.toOption,
      Some(LeagueError.DuplicateId("Team"))
    )
  }

  (0 to 4).foreach { count =>
    test(s"rejects a referee count of $count") {
      assertInvalidInput(FixtureGenerator.generate(teams, makeReferees(count), firstSaturday))
    }
  }

  test("rejects duplicate referee IDs even when user records differ") {
    val duplicate = required(User.create(referees.head.id, "Different user", Role.Referee, None, "test"))
    val duplicateReferees = referees.init :+ duplicate
    assertEquals(duplicateReferees.distinct.size, 6)
    assertEquals(
      FixtureGenerator.generate(teams, duplicateReferees, firstSaturday).left.toOption,
      Some(LeagueError.DuplicateId("User"))
    )
  }

  List(Role.Admin, Role.Manager).foreach { role =>
    test(s"rejects a $role in the referee list even with five valid referees") {
      val mixedRoles = referees.init :+ makeUser(6, role)
      assertInvalidInput(FixtureGenerator.generate(teams, mixedRoles, firstSaturday))
    }
  }

  (1 to 6).foreach { offset =>
    val date = firstSaturday.plusDays(offset.toLong)
    test(s"rejects a first date on ${date.getDayOfWeek}") {
      assertInvalidInput(FixtureGenerator.generate(teams, referees, date))
    }
  }

  test("rejects a Saturday too late to represent the complete season") {
    val date = LocalDate.MAX.`with`(TemporalAdjusters.previousOrSame(DayOfWeek.SATURDAY))
    assertInvalidInput(FixtureGenerator.generate(teams, referees, date))
  }

  test("accepts the latest Saturday that can fit the complete season") {
    val date = LocalDate.of(9999, 12, 31).minusWeeks(17).`with`(TemporalAdjusters.previousOrSame(DayOfWeek.SATURDAY))
    val fixtures = required(FixtureGenerator.generate(teams, referees, date))
    assertEquals(fixtures.size, 90)
    assertEquals(fixtures.last.kickOff.toLocalDate, date.plusWeeks(17))
  }
