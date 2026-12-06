package calculation

import model._

object GoalStatistics:

  def scoreFromEvents(
                       fixture: Fixture,
                       events: List[MatchEvent]
                     ): (Int, Int) =
    events.foldLeft((0,0)) {(acc, event) =>
      val isOwnGoal = event.eventType == EventType.OwnGoal
      val isHome = event.teamId == fixture.homeTeamId

      (isOwnGoal, isHome) match
        case(true, true) => (acc._1, acc._2 + 1)
        case(true,false) => (acc._1+1, acc._2)
        case(false, true) => (acc._1+1, acc._2 )
        case(false, false) => (acc._1, acc._2 +1)
    }

  def playerGoals(
                 playerId: PlayerId,
                 events: List[MatchEvent]
               ): Int =
    events.filter(_.playerId == playerId).foldLeft(0) { (acc, event) =>
      val isOwnGoal = event.eventType == EventType.OwnGoal
      if isOwnGoal then
        acc
      else
        acc + 1
    }

  def topScorers(
                players: Map[PlayerId, Player],
                events: List[MatchEvent]
                ): List[ScorerEntry] =
    players.values
      .map(player =>
          ScorerEntry(
            player,
            playerGoals(player.playerId, events)
          )
        )
      .filter(_.score > 0)
      .toList
      .sortBy(entry => (-entry.score, entry.player.name, entry.player.playerId.value))
