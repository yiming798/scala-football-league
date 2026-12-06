package calculation
import model._
import TeamForm._

object LeagueTable {
  def teamStatistics(
                      teamId: TeamId,
                      fixtures: List[Fixture],
                      results: Map[FixtureId, Result]
                    ): TeamStats = {
    fixtures.filter(
      fixture => (fixture.homeTeamId == teamId || fixture.awayTeamId == teamId)
      &&
        fixture.status == FixtureStatus.Played
    ).flatMap(fixture =>
      results.get(fixture.id).map(result =>
        (fixture, result)
      )
    ).foldLeft(TeamStats()){
      case (acc, (fixture, result)) =>
        val isHome = fixture.homeTeamId == teamId

        val gf =
          if isHome then result.homeGoals
          else result.awayGoals

        val ga =
          if isHome then result.awayGoals
          else result.homeGoals
        matchOutcome(teamId, fixture, result) match
          case Some(MatchOutcome.Win) =>
            acc.copy(
              won = acc.won + 1,
              goalsFor = acc.goalsFor + gf,
              goalsAgainst = acc.goalsAgainst + ga
            )

          case Some(MatchOutcome.Draw) =>
            acc.copy(
              drawn = acc.drawn + 1,
              goalsFor = acc.goalsFor + gf,
              goalsAgainst = acc.goalsAgainst + ga
            )

          case Some(MatchOutcome.Loss) =>
            acc.copy(
              lost = acc.lost + 1,
              goalsFor = acc.goalsFor + gf,
              goalsAgainst = acc.goalsAgainst + ga
            )

          case None =>
            acc
        }
      }


  def leagueTable(
                   teams: Map[TeamId, Team],
                   fixtures: List[Fixture],
                   results: Map[FixtureId, Result]
                 ): List[LeagueTableEntry] =

    val entries = teams.values.map { team =>
    val stats = teamStatistics(team.id, fixtures, results)
    LeagueTableEntry(team, stats)
  }.toList

    val grouped = entries.groupBy(entry => (
      entry.stats.points,
      entry.stats.goalDifference,
      entry.stats.goalsFor
    ))

    grouped.toList
      .sortBy { case ((pts, gd, gf), _) =>
        (-pts, -gd, -gf)
      }
      .flatMap { case (_, group) =>

        val tiedTeamIds = group.map(_.team.id).toSet

        group.sortBy(entry => (
          -headToHeadPoints(
            entry.team.id,
            tiedTeamIds,
            fixtures,
            results
          ),
          entry.team.name
        ))
      }

  private def headToHeadPoints(
                                teamId: TeamId,
                                tiedTeamIds: Set[TeamId],
                                fixtures: List[Fixture],
                                results: Map[FixtureId, Result]
                              ): Int =

    val tiedFixtures = fixtures.filter(fixture =>
      tiedTeamIds.contains(fixture.homeTeamId) &&
        tiedTeamIds.contains(fixture.awayTeamId)
    )

    teamStatistics(teamId, tiedFixtures, results).points
}
