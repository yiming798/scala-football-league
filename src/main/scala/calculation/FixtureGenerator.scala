package calculation

import java.time.{DayOfWeek, LocalDate}
import model.{Fixture, FixtureId, FixtureStatus, Role, Team, TeamId, User, UserId}
import validation.LeagueError
import validation.LeagueError.{DuplicateId, InvalidInput}

object FixtureGenerator:
  private val TeamCount = 10
  private val FixturesPerRound = TeamCount / 2
  private val RoundsPerHalf = TeamCount - 1
  private val TotalRounds = RoundsPerHalf * 2
  private type Pairing = (TeamId, TeamId)

  def generate(
      teams: List[Team],
      referees: List[User],
      firstSaturday: LocalDate
  ): Either[LeagueError, List[Fixture]] =
    for
      _ <- validateTeams(teams)
      _ <- validateReferees(referees)
      _ <- validateDate(firstSaturday)
      firstLeg = firstHalf(teams.map(_.id))
      secondLeg = firstLeg.map(_.map(_.swap))
      fixtures <- createFixtures(firstLeg ++ secondLeg, referees.map(_.id).toVector, firstSaturday)
    yield fixtures

  private def validateTeams(teams: List[Team]): Either[LeagueError, Unit] =
    if teams.size != TeamCount then Left(InvalidInput("Exactly 10 teams are required."))
    else if teams.map(_.id).distinct.size != teams.size then Left(DuplicateId("Team"))
    else Right(())

  private def validateReferees(referees: List[User]): Either[LeagueError, Unit] =
    if referees.size < FixturesPerRound then
      Left(InvalidInput("At least 5 referees are required."))
    else if referees.map(_.id).distinct.size != referees.size then Left(DuplicateId("User"))
    else if referees.exists(_.role != Role.Referee) then
      Left(InvalidInput("Every supplied referee must have the Referee role."))
    else Right(())

  private def validateDate(firstSaturday: LocalDate): Either[LeagueError, Unit] =
    if firstSaturday.getDayOfWeek != DayOfWeek.SATURDAY then
      Left(InvalidInput("The first fixture date must be a Saturday."))
    else if firstSaturday.getYear < 1 || firstSaturday.isAfter(LocalDate.of(9999, 12, 31).minusWeeks(TotalRounds - 1L)) then
      Left(InvalidInput("The first Saturday is too late to fit all 18 rounds."))
    else Right(())

  private def rotate(order: List[TeamId]): List[TeamId] =
    order.head :: order.last :: order.tail.init

  private def firstHalf(teamIds: List[TeamId]): List[List[Pairing]] =
    List.iterate(teamIds, RoundsPerHalf)(rotate).zipWithIndex.map:
      case (order, roundIndex) => pairRound(order, roundIndex)

  private def pairRound(order: List[TeamId], roundIndex: Int): List[Pairing] =
    val (left, right) = order.splitAt(FixturesPerRound)
    left.zip(right.reverse).zipWithIndex.map:
      case ((first, second), slot) =>
        // Alternating the anchored pair by round limits home/away runs to two.
        val reverse = if slot == 0 then roundIndex % 2 == 1 else slot % 2 == 1
        if reverse then (second, first) else (first, second)

  private def createFixtures(
      rounds: List[List[Pairing]],
      refereeIds: Vector[UserId],
      firstSaturday: LocalDate
  ): Either[LeagueError, List[Fixture]] =
    val fixtures = rounds.zipWithIndex.flatMap:
      case (pairings, roundIndex) =>
        pairings.zipWithIndex.map:
          case ((home, away), slot) =>
            val index = roundIndex * FixturesPerRound + slot
            Fixture.create(
              FixtureId("F" + ("00" + (index + 1).toString).takeRight(3)),
              roundIndex + 1,
              firstSaturday.plusWeeks(roundIndex.toLong).atTime(15, 0),
              home,
              away,
              refereeIds(index % refereeIds.size),
              FixtureStatus.Scheduled
            )
    fixtures.foldRight[Either[LeagueError, List[Fixture]]](Right(Nil)):
      (fixture, rest) => fixture.flatMap(value => rest.map(value :: _))
