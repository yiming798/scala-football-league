package model

case class TeamStats(
                      won: Int = 0,
                      drawn: Int = 0,
                      lost: Int = 0,
                      goalsFor: Int = 0,
                      goalsAgainst: Int = 0
                    ):

  def played: Int =
    won + drawn + lost

  def goalDifference: Int =
    goalsFor - goalsAgainst

  def points: Int =
    won * 3 + drawn

