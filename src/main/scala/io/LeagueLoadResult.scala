package io
import core.League
import validation.LeagueError

case class LeagueLoadResult(
                           league: League,
                           errors: List[LeagueError]
                           )
