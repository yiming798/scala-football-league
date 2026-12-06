package web

import core.League
import io.CsvParser
import model.*
import ujson.Value
import validation.LeagueError

object JsonInput:
  def text(json: Value, field: String): Either[LeagueError, String] =
    json.objOpt.flatMap(_.get(field)).flatMap(_.strOpt)
      .filter(s => s.nonEmpty && s.length <= 1024)
      .toRight(LeagueError.InvalidInput(s"$field is required and must be text."))

  def integer(json: Value, field: String): Either[LeagueError, Int] =
    json.objOpt.flatMap(_.get(field)).flatMap(_.numOpt).filter(_.isValidInt)
      .map(_.toInt).toRight(LeagueError.InvalidInput(s"$field must be a whole number."))

  def events(json: Value, fixtureId: FixtureId, league: League): Either[LeagueError, List[MatchEvent]] =
    for
      values <- json.objOpt.flatMap(_.get("events")).flatMap(_.arrOpt)
        .toRight(LeagueError.InvalidInput("events must be a list."))
      parsed <- values.toList.foldLeft[Either[LeagueError, List[MatchEvent]]](Right(Nil)) {
        (acc, value) => for
          existing <- acc
          event <- event(value, fixtureId, league)
        yield event :: existing
      }
    yield parsed.reverse

  private def event(json: Value, fixtureId: FixtureId, league: League): Either[LeagueError, MatchEvent] =
    for
      minute <- integer(json, "minute")
      playerId <- text(json, "playerId")
      player <- league.findPlayer(PlayerId(playerId)).toRight(LeagueError.UnknownId("Player"))
      kind <- text(json, "eventType").flatMap(CsvParser.parseEventType)
      event <- MatchEvent.create(fixtureId, minute, player.teamId, player.playerId, kind)
    yield event
