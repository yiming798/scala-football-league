package calculation

import model.*
import TeamForm.matchOutcome

/** Pure league-table calculations: one team's statistics and the complete ranking rules. */
object LeagueTable:
  def teamStatistics(teamId: TeamId, fixtures: List[Fixture], results: Map[FixtureId, Result]): TeamStats =
    playedMatches(teamId, fixtures, results).foldLeft(TeamStats()) { case (stats, (fixture, result)) =>
      addMatch(stats, teamId, fixture, result)
    }

  private def playedMatches(
    teamId: TeamId,
    fixtures: List[Fixture],
    results: Map[FixtureId, Result]
  ): List[(Fixture, Result)] =
    fixtures
      .filter(fixture => fixture.status == FixtureStatus.Played &&
        (fixture.homeTeamId == teamId || fixture.awayTeamId == teamId))
      .flatMap(fixture => results.get(fixture.id).map(result => (fixture, result)))

  private def addMatch(stats: TeamStats, teamId: TeamId, fixture: Fixture, result: Result): TeamStats =
    val (scored, conceded) =
      if fixture.homeTeamId == teamId then (result.homeGoals, result.awayGoals)
      else (result.awayGoals, result.homeGoals)
    val withGoals = stats.copy(goalsFor = stats.goalsFor + scored, goalsAgainst = stats.goalsAgainst + conceded)
    matchOutcome(teamId, fixture, result) match
      case Some(MatchOutcome.Win) => withGoals.copy(won = stats.won + 1)
      case Some(MatchOutcome.Draw) => withGoals.copy(drawn = stats.drawn + 1)
      case Some(MatchOutcome.Loss) => withGoals.copy(lost = stats.lost + 1)
      case None => stats

  def leagueTable(
    teams: Map[TeamId, Team],
    fixtures: List[Fixture],
    results: Map[FixtureId, Result]
  ): List[LeagueTableEntry] =
    teams.values.toList
      .map(team => LeagueTableEntry(team, teamStatistics(team.id, fixtures, results)))
      .groupBy(entry => (entry.stats.points, entry.stats.goalDifference, entry.stats.goalsFor))
      .toList
      .sortBy { case ((points, goalDifference, goalsFor), _) => (-points, -goalDifference, -goalsFor) }
      .flatMap { case (_, tiedEntries) => orderTiedEntries(tiedEntries, fixtures, results) }

  // Teams still level on points, goal difference and goals scored are separated by the points
  // won in the matches between themselves, and finally by team name.
  private def orderTiedEntries(
    tiedEntries: List[LeagueTableEntry],
    fixtures: List[Fixture],
    results: Map[FixtureId, Result]
  ): List[LeagueTableEntry] =
    val tiedTeamIds = tiedEntries.map(_.team.id).toSet
    tiedEntries.sortBy(entry =>
      (-headToHeadPoints(entry.team.id, tiedTeamIds, fixtures, results), entry.team.name))

  private def headToHeadPoints(
    teamId: TeamId,
    tiedTeamIds: Set[TeamId],
    fixtures: List[Fixture],
    results: Map[FixtureId, Result]
  ): Int =
    val tiedFixtures = fixtures.filter(fixture =>
      tiedTeamIds.contains(fixture.homeTeamId) && tiedTeamIds.contains(fixture.awayTeamId))
    teamStatistics(teamId, tiedFixtures, results).points
