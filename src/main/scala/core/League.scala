package core

import java.time.{LocalDate, LocalDateTime}
import calculation.{FixtureGenerator, GoalStatistics, LeagueTable, TeamForm}
import model.*
import validation.{LeagueError, Validation}

case class League(
  players: Map[PlayerId, Player],
  teams: Map[TeamId, Team],
  fixtures: Map[FixtureId, Fixture],
  users: Map[UserId, User],
  results: Map[FixtureId, Result],
  events: Map[FixtureId, List[MatchEvent]]
):
  def findPlayer(id: PlayerId): Option[Player] = players.get(id)

  def findTeam(id: TeamId): Option[Team] = teams.get(id)

  def findFixture(id: FixtureId): Option[Fixture] = fixtures.get(id)

  def findUser(id: UserId): Option[User] = users.get(id)

  def findResult(id: FixtureId): Option[Result] = results.get(id)

  def findEvents(id: FixtureId): List[MatchEvent] = events.getOrElse(id, Nil)

  def playersByTeam(id: TeamId): List[Player] =
    players.values.filter(_.teamId == id).toList.sortBy(p => (p.shirtNumber, p.playerId.value))

  private def orderedFixtures: List[Fixture] =
    fixtures.values.toList.sortBy(f => (f.round, f.kickOff, f.id.value))

  def fixturesByTeam(teamId: TeamId): List[Fixture] =
    orderedFixtures.filter(f => f.homeTeamId == teamId || f.awayTeamId == teamId)

  def fixturesByRound(round: Int): List[Fixture] =
    orderedFixtures.filter(_.round == round)

  def fixturesByReferee(refereeId: UserId): List[Fixture] =
    orderedFixtures.filter(_.refereeId == refereeId)

  def playedFixturesByTeam(teamId: TeamId): List[Fixture] =
    fixturesByTeam(teamId).filter(_.status == FixtureStatus.Played)

  def allEvents: List[MatchEvent] =
    events.toList.sortBy(_._1.value).flatMap(_._2)

  def eventsByPlayer(playerId: PlayerId): List[MatchEvent] =
    allEvents.filter(_.playerId == playerId)

  def leagueTable: List[LeagueTableEntry] =
    LeagueTable.leagueTable(teams, orderedFixtures, results)

  def topScorers: List[ScorerEntry] =
    GoalStatistics.topScorers(players, allEvents)

  def teamForm(teamId: TeamId): List[MatchOutcome] =
    TeamForm.teamForm(teamId, orderedFixtures, results)

  def playerGoals(playerId: PlayerId): Int =
    GoalStatistics.playerGoals(playerId, allEvents)

  def scoreFromEvents(fixtureId: FixtureId): Option[(Int, Int)] =
    findFixture(fixtureId).map(fixture => GoalStatistics.scoreFromEvents(fixture, findEvents(fixtureId)))

  private def actorWithRole(actorId: UserId, role: Role): Either[LeagueError, User] =
    for
      _ <- Validation.userId(actorId)
      actor <- findUser(actorId).toRight(LeagueError.UnknownId("User"))
      _ <- Either.cond(actor.role == role, (), LeagueError.PermissionDenied(s"$role role required"))
    yield actor

  def managerTeam(actorId: UserId): Either[LeagueError, TeamId] =
    for
      actor <- actorWithRole(actorId, Role.Manager)
      teamId <- actor.team.toRight(LeagueError.InvalidRoleTeam(actor.role, actor.team))
      _ <- Either.cond(teams.contains(teamId), (), LeagueError.InvalidReference("User", "Team"))
    yield teamId

  def refereeFixtures(actorId: UserId): Either[LeagueError, List[Fixture]] =
    actorWithRole(actorId, Role.Referee).map(_ => fixturesByReferee(actorId))

  private def nextPlayerId: Either[LeagueError, PlayerId] =
    Validation.all(players.keys)(Validation.playerId).map { _ =>
      val numbers = players.keys.map(_.value.drop(1)).toList
      val next = (numbers.map(BigInt(_)).foldLeft(BigInt(0))(_ max _) + 1).toString
      val width = numbers.map(_.length).foldLeft(4)(_ max _)
      PlayerId("P" + ("0" * (width - next.length).max(0)) + next)
    }

  def registerPlayer(
    actorId: UserId,
    teamId: TeamId,
    name: String,
    dateOfBirth: LocalDate,
    position: Position,
    shirtNumber: Int,
    today: LocalDate
  ): Either[LeagueError, League] =
    for
      ownTeam <- managerTeam(actorId)
      _ <- Validation.teamId(teamId)
      _ <- Either.cond(teams.contains(teamId), (), LeagueError.UnknownId("Team"))
      _ <- Either.cond(ownTeam == teamId, (), LeagueError.PermissionDenied("Managers can only register their own players"))
      _ <- Validation.birthDate(dateOfBirth, today)
      id <- nextPlayerId
      player <- Player.create(id, teamId, name, dateOfBirth, position, shirtNumber)
      squad = playersByTeam(teamId)
      _ <- Either.cond(squad.size < 25, (), LeagueError.SquadFull(teamId))
      _ <- Either.cond(!squad.exists(_.shirtNumber == shirtNumber), (), LeagueError.DuplicateShirtNumber(teamId, shirtNumber))
    yield copy(players = players.updated(id, player))

  def recordResult(
    actorId: UserId,
    fixtureId: FixtureId,
    homeGoals: Int,
    awayGoals: Int,
    matchEvents: List[MatchEvent],
    recordedAt: LocalDateTime
  ): Either[LeagueError, League] =
    for
      _ <- actorWithRole(actorId, Role.Referee)
      _ <- Validation.fixtureId(fixtureId)
      fixture <- findFixture(fixtureId).toRight(LeagueError.UnknownId("Fixture"))
      _ <- Either.cond(fixture.refereeId == actorId, (), LeagueError.PermissionDenied("Only the assigned referee can record this result"))
      _ <- Either.cond(fixture.status == FixtureStatus.Scheduled && !results.contains(fixtureId),
        (), LeagueError.InvalidOperation("A result can only be recorded once for a scheduled fixture"))
      result <- Result.create(fixtureId, homeGoals, awayGoals, actorId, recordedAt)
      _ <- League.validateResultTime(result, fixture)
      _ <- Validation.all(matchEvents)(event => League.validateEvent(event, fixture, players))
      _ <- League.validateScore(result, fixture, matchEvents)
      played <- Fixture.create(fixture.id, fixture.round, fixture.kickOff, fixture.homeTeamId,
        fixture.awayTeamId, fixture.refereeId, FixtureStatus.Played)
    yield copy(
      fixtures = fixtures.updated(fixtureId, played),
      results = results.updated(fixtureId, result),
      events = events.updated(fixtureId, matchEvents)
    )

  def startNewSeason(actorId: UserId, firstSaturday: LocalDate): Either[LeagueError, League] =
    for
      _ <- actorWithRole(actorId, Role.Admin)
      _ <- Validation.date(firstSaturday)
      generated <- FixtureGenerator.generate(
        teams.values.toList.sortBy(_.id.value),
        users.values.filter(_.role == Role.Referee).toList.sortBy(_.id.value),
        firstSaturday
      )
      league <- League.fromRecords(players.values.toList, teams.values.toList, generated, users.values.toList, Nil, Nil)
    yield league

object League:
  def fromRecords(
    _players: List[Player],
    _teams: List[Team],
    _fixtures: List[Fixture],
    _users: List[User],
    _results: List[Result],
    _events: List[MatchEvent]
  ): Either[LeagueError, League] =
    for
      _ <- Validation.all(_players)(p => Player.create(p.playerId, p.teamId, p.name, p.dateOfBirth, p.position, p.shirtNumber))
      _ <- Validation.all(_teams)(t => Team.create(t.id, t.name, t.homeGround, t.foundedYear))
      _ <- Validation.all(_fixtures)(f => Fixture.create(f.id, f.round, f.kickOff, f.homeTeamId, f.awayTeamId, f.refereeId, f.status))
      _ <- Validation.all(_users)(u => User.create(u.id, u.name, u.role, u.team, u.passwordHash))
      _ <- Validation.all(_results)(r => Result.create(r.id, r.homeGoals, r.awayGoals, r.recordedBy, r.time))
      _ <- Validation.all(_events)(e => MatchEvent.create(e.id, e.minute, e.teamId, e.playerId, e.eventType))
      _ <- validateUniqueIds(_players, _.playerId, "Player")
      _ <- validateUniqueIds(_teams, _.id, "Team")
      _ <- validateUniqueIds(_fixtures, _.id, "Fixture")
      _ <- validateUniqueIds(_users, _.id, "User")
      _ <- validateUniqueIds(_results, _.id, "Result")
      players = _players.map(p => p.playerId -> p).toMap
      teams = _teams.map(t => t.id -> t).toMap
      fixtures = _fixtures.map(f => f.id -> f).toMap
      users = _users.map(u => u.id -> u).toMap
      results = _results.map(r => r.id -> r).toMap
      events = _events.groupBy(_.id)
      _ <- validatePlayerReferences(players, teams)
      _ <- validateUserReferences(users, teams)
      _ <- validateFixtureReferences(fixtures, teams, users)
      _ <- validateResultReferences(results, fixtures, users)
      _ <- validateEventReferences(events, fixtures, teams, players)
      _ <- validateSquads(_players)
      _ <- validateRefereeRoles(fixtures, users)
      _ <- validateFixtureStatus(fixtures, results)
      _ <- validateResultReferees(results, fixtures)
      _ <- validateEventConsistency(events, fixtures, players)
      _ <- Validation.all(_results) { result =>
        val fixture = fixtures(result.id)
        for
          _ <- validateResultTime(result, fixture)
          _ <- validateScore(result, fixture, events.getOrElse(result.id, Nil))
        yield ()
      }
    yield League(players, teams, fixtures, users, results, events)

  private def validateUniqueIds[A, K](entities: List[A], getId: A => K, entityName: String): Either[LeagueError, Unit] =
    Either.cond(entities.map(getId).distinct.size == entities.size, (), LeagueError.DuplicateId(entityName))

  private def validateSquads(players: List[Player]): Either[LeagueError, Unit] =
    Validation.all(players.groupBy(_.teamId).toList.sortBy(_._1.value)) { case (teamId, squad) =>
      val duplicate = squad.groupBy(_.shirtNumber).toList.sortBy(_._1).find(_._2.size > 1)
      for
        _ <- Either.cond(squad.size <= 25, (), LeagueError.SquadFull(teamId))
        _ <- duplicate match
          case Some((number, _)) => Left(LeagueError.DuplicateShirtNumber(teamId, number))
          case None => Right(())
      yield ()
    }

  def validatePlayerReferences(players: Map[PlayerId, Player], teams: Map[TeamId, Team]): Either[LeagueError, Unit] =
    Either.cond(players.values.forall(p => teams.contains(p.teamId)),
      (), LeagueError.InvalidReference("Player", "Team"))

  def validateUserReferences(users: Map[UserId, User], teams: Map[TeamId, Team]): Either[LeagueError, Unit] =
    Either.cond(users.values.forall(u => u.team.forall(teams.contains)),
      (), LeagueError.InvalidReference("User", "Team"))

  def validateFixtureReferences(
    fixtures: Map[FixtureId, Fixture], teams: Map[TeamId, Team], users: Map[UserId, User]
  ): Either[LeagueError, Unit] =
    Either.cond(fixtures.values.forall(f =>
      teams.contains(f.homeTeamId) && teams.contains(f.awayTeamId) && users.contains(f.refereeId)),
      (), LeagueError.InvalidReference("Fixture", "Team && User"))

  def validateResultReferences(
    results: Map[FixtureId, Result], fixtures: Map[FixtureId, Fixture], users: Map[UserId, User]
  ): Either[LeagueError, Unit] =
    Either.cond(results.values.forall(r => fixtures.contains(r.id) && users.contains(r.recordedBy)),
      (), LeagueError.InvalidReference("Result", "Fixture && User"))

  def validateEventReferences(
    events: Map[FixtureId, List[MatchEvent]], fixtures: Map[FixtureId, Fixture],
    teams: Map[TeamId, Team], players: Map[PlayerId, Player]
  ): Either[LeagueError, Unit] =
    Either.cond(events.forall { case (id, matchEvents) =>
      fixtures.contains(id) && matchEvents.forall(e => e.id == id && teams.contains(e.teamId) && players.contains(e.playerId))
    }, (), LeagueError.InvalidReference("MatchEvent", "Fixture && Team && Player"))

  def validateRefereeRoles(fixtures: Map[FixtureId, Fixture], users: Map[UserId, User]): Either[LeagueError, Unit] =
    Validation.all(fixtures.values) { fixture =>
      Either.cond(users.get(fixture.refereeId).exists(_.role == Role.Referee),
        (), LeagueError.InvalidRefereeRole(fixture.id))
    }

  private def validateFixtureStatus(fixtures: Map[FixtureId, Fixture], results: Map[FixtureId, Result]): Either[LeagueError, Unit] =
    Validation.all(fixtures.values) { fixture =>
      Either.cond((fixture.status == FixtureStatus.Played) == results.contains(fixture.id),
        (), LeagueError.InconsistentFixtureStatus(fixture.id))
    }

  private def validateResultReferees(results: Map[FixtureId, Result], fixtures: Map[FixtureId, Fixture]): Either[LeagueError, Unit] =
    Validation.all(results.values) { result =>
      Either.cond(fixtures.get(result.id).exists(_.refereeId == result.recordedBy),
        (), LeagueError.InconsistentResultReferee(result.id))
    }

  private def validateEventConsistency(
    events: Map[FixtureId, List[MatchEvent]], fixtures: Map[FixtureId, Fixture], players: Map[PlayerId, Player]
  ): Either[LeagueError, Unit] =
    Validation.all(events.values.flatten) { event =>
      val fixture = fixtures(event.id)
      for
        _ <- Either.cond(fixture.status == FixtureStatus.Played, (), LeagueError.InconsistentMatchEvent(event.id))
        _ <- validateEvent(event, fixture, players)
      yield ()
    }

  private def validateEvent(event: MatchEvent, fixture: Fixture, players: Map[PlayerId, Player]): Either[LeagueError, Unit] =
    for
      _ <- MatchEvent.create(event.id, event.minute, event.teamId, event.playerId, event.eventType)
      _ <- Either.cond(event.id == fixture.id, (), LeagueError.InconsistentMatchEvent(fixture.id))
      player <- players.get(event.playerId).toRight(LeagueError.InvalidReference("MatchEvent", "Player"))
      _ <- Either.cond(player.teamId == event.teamId &&
        (event.teamId == fixture.homeTeamId || event.teamId == fixture.awayTeamId),
        (), LeagueError.InconsistentMatchEvent(fixture.id))
    yield ()

  private def validateResultTime(result: Result, fixture: Fixture): Either[LeagueError, Unit] =
    Either.cond(result.time.isAfter(fixture.kickOff), (), LeagueError.InvalidOperation("Kickoff must be before the result recording time"))

  private def validateScore(result: Result, fixture: Fixture, events: List[MatchEvent]): Either[LeagueError, Unit] =
    Either.cond(GoalStatistics.scoreFromEvents(fixture, events) == (result.homeGoals, result.awayGoals),
      (), LeagueError.ScoreMismatch(fixture.id))
