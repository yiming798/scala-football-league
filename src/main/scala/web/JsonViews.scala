package web

import core.League
import java.time.LocalDateTime
import model.*
import ujson.{Arr, Null, Obj, Value}

object JsonViews:
  def user(value: User, league: League): Value = Obj(
    "id" -> value.id.value, "name" -> value.name, "role" -> value.role.toString,
    "teamId" -> value.team.map(t => ujson.Str(t.value)).getOrElse(Null),
    "team" -> value.team.flatMap(league.findTeam).map(t => ujson.Str(t.name)).getOrElse(Null)
  )

  def state(league: League, actor: User, seasonName: String, now: LocalDateTime): Value = Obj(
    "user" -> user(actor, league), "seasonName" -> seasonName,
    "teams" -> Arr.from(league.teams.values.toList.sortBy(_.name).map(team)),
    "table" -> table(league),
    "fixtures" -> Arr.from(league.fixtures.values.toList.sortBy(f => (f.round, f.id.value))
      .map(f => fixture(f, league, actor, now))),
    "scorers" -> Arr.from(league.topScorers.map(entry => Obj(
      "playerId" -> entry.player.playerId.value, "name" -> entry.player.name,
      "team" -> league.teams(entry.player.teamId).name, "goals" -> entry.score))),
    "squad" -> squad(league, actor), "form" -> actor.team.map(form(league, _)).getOrElse(""),
    "players" -> selectablePlayers(league, actor),
    "stats" -> Obj("teams" -> league.teams.size, "fixtures" -> league.fixtures.size,
      "played" -> league.results.size,
      "goals" -> league.results.values.map(r => r.homeGoals + r.awayGoals).sum)
  )

  private def team(value: Team): Value = Obj(
    "id" -> value.id.value, "name" -> value.name,
    "homeGround" -> value.homeGround, "foundedYear" -> value.foundedYear
  )

  private def form(league: League, teamId: TeamId): String =
    league.teamForm(teamId).map {
      case MatchOutcome.Win => "W"
      case MatchOutcome.Draw => "D"
      case MatchOutcome.Loss => "L"
    }.mkString

  private def table(league: League): Value =
    Arr.from(league.leagueTable.zipWithIndex.map { case (entry, index) =>
      val stats = entry.stats
      Obj("position" -> (index + 1), "teamId" -> entry.team.id.value, "team" -> entry.team.name,
        "played" -> stats.played, "won" -> stats.won, "drawn" -> stats.drawn,
        "lost" -> stats.lost, "goalsFor" -> stats.goalsFor, "goalsAgainst" -> stats.goalsAgainst,
        "goalDifference" -> stats.goalDifference, "points" -> stats.points,
        "form" -> form(league, entry.team.id))
    })

  private def fixture(value: Fixture, league: League, actor: User, now: LocalDateTime): Value =
    val result = league.findResult(value.id)
    Obj("id" -> value.id.value, "round" -> value.round, "kickOff" -> value.kickOff.toString,
      "homeTeamId" -> value.homeTeamId.value, "awayTeamId" -> value.awayTeamId.value,
      "homeTeam" -> league.teams(value.homeTeamId).name,
      "awayTeam" -> league.teams(value.awayTeamId).name,
      "refereeId" -> value.refereeId.value, "referee" -> league.users(value.refereeId).name,
      "status" -> value.status.toString,
      "homeGoals" -> result.map(r => ujson.Num(r.homeGoals)).getOrElse(Null),
      "awayGoals" -> result.map(r => ujson.Num(r.awayGoals)).getOrElse(Null),
      "recordable" -> (actor.role == Role.Referee && value.refereeId == actor.id &&
        value.status == FixtureStatus.Scheduled && value.kickOff.isBefore(now)),
      "events" -> Arr.from(league.findEvents(value.id).sortBy(_.minute).map(event(_, league))))

  private def event(value: MatchEvent, league: League): Value = Obj(
    "minute" -> value.minute, "playerId" -> value.playerId.value,
    "player" -> league.players(value.playerId).name,
    "teamId" -> value.teamId.value, "team" -> league.teams(value.teamId).name,
    "eventType" -> value.eventType.toString
  )

  private def squad(league: League, actor: User): Value =
    val players = if actor.role == Role.Manager then actor.team.toList.flatMap(league.playersByTeam) else Nil
    Arr.from(players.map(p => Obj("id" -> p.playerId.value, "name" -> p.name,
      "teamId" -> p.teamId.value, "dateOfBirth" -> p.dateOfBirth.toString,
      "position" -> p.position.toString, "shirtNumber" -> p.shirtNumber,
      "goals" -> league.playerGoals(p.playerId))))

  private def selectablePlayers(league: League, actor: User): Value =
    val players = if actor.role == Role.Referee then league.players.values.toList else Nil
    Arr.from(players.sortBy(p => (p.teamId.value, p.shirtNumber)).map(p => Obj(
      "id" -> p.playerId.value, "name" -> p.name, "teamId" -> p.teamId.value,
      "shirtNumber" -> p.shirtNumber)))
