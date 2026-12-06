package calculation
import model._

object TeamForm {
  def matchOutcome(
                    teamId: TeamId,
                    fixture: Fixture,
                    result: Result
                  ): Option[MatchOutcome] =

    if teamId == fixture.homeTeamId then
      if result.homeGoals > result.awayGoals then
        Some(MatchOutcome.Win)
      else if result.homeGoals == result.awayGoals then
        Some(MatchOutcome.Draw)
      else
        Some(MatchOutcome.Loss)

    else if teamId == fixture.awayTeamId then
      if result.awayGoals > result.homeGoals then
        Some(MatchOutcome.Win)
      else if result.awayGoals == result.homeGoals then
        Some(MatchOutcome.Draw)
      else
        Some(MatchOutcome.Loss)

    else
      None


  def teamForm(
                teamId: TeamId,
                fixtures: List[Fixture],
                results: Map[FixtureId, Result]
              ): List[MatchOutcome] =

    fixtures
      .filter(fixture =>
        (fixture.homeTeamId == teamId || fixture.awayTeamId == teamId) &&
          fixture.status == FixtureStatus.Played && results.contains(fixture.id))
      .sortBy(fixture => (fixture.kickOff, fixture.round, fixture.id.value))
      .takeRight(5)
      .flatMap(fixture =>
        results.get(fixture.id).flatMap(result =>
          matchOutcome(teamId, fixture, result)
        )
      )
}
