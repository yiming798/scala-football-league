package validation

import java.time.{LocalDate, LocalDateTime}
import model.*
import validation.LeagueError.*

object Validation:
  def input(valid: Boolean, message: String): Either[LeagueError, Unit] =
    Either.cond(valid, (), InvalidInput(message))

  def required(value: Any, label: String): Either[LeagueError, Unit] =
    input(value != null, s"$label is required")

  private def safeCharacters(value: String): Boolean =
    !value.exists(c => Character.isISOControl(c) ||
      Set(Character.FORMAT.toInt, Character.LINE_SEPARATOR.toInt, Character.PARAGRAPH_SEPARATOR.toInt)
        .contains(Character.getType(c)))

  def text(value: String, label: String, allowCommas: Boolean = false): Either[LeagueError, Unit] =
    input(value != null && value.trim.nonEmpty && safeCharacters(value) &&
      (allowCommas || !value.contains(',')), s"$label must be non-empty, single-line text")

  def name(value: String): Either[LeagueError, Unit] =
    for
      _ <- text(value, "Name")
      _ <- input(value.length <= 100 && value.exists(_.isLetter) &&
        value.matches("[\\p{L}\\p{M} .'’\\-]+"), "Name must contain letters and normal name punctuation")
    yield ()

  private def identifier(value: String, pattern: String, label: String): Either[LeagueError, Unit] =
    input(value != null && value.matches(pattern) && value.drop(1).exists(_ != '0'),
      s"Invalid $label ID")

  def playerId(id: PlayerId): Either[LeagueError, Unit] =
    identifier(Option(id).map(_.value).orNull, "P[0-9]+", "player")

  def teamId(id: TeamId): Either[LeagueError, Unit] =
    identifier(Option(id).map(_.value).orNull, "T[0-9]+", "team")

  def fixtureId(id: FixtureId): Either[LeagueError, Unit] =
    identifier(Option(id).map(_.value).orNull, "F[0-9]+", "fixture")

  def userId(id: UserId): Either[LeagueError, Unit] =
    identifier(Option(id).map(_.value).orNull, "[AMR][0-9]+", "user")

  def date(value: LocalDate): Either[LeagueError, Unit] =
    Either.cond(value != null && value.getYear >= 1 && value.getYear <= 9999,
      (), InvalidDate(String.valueOf(value)))

  def dateTime(value: LocalDateTime): Either[LeagueError, Unit] =
    Either.cond(value != null && value.getYear >= 1 && value.getYear <= 9999,
      (), InvalidDateTime(String.valueOf(value)))

  def birthDate(value: LocalDate, today: LocalDate): Either[LeagueError, Unit] =
    for
      _ <- date(value)
      _ <- date(today)
      _ <- Either.cond(!value.isAfter(today), (), InvalidDate(value.toString))
    yield ()

  def all[A, B](values: Iterable[A])(validate: A => Either[LeagueError, B]): Either[LeagueError, Unit] =
    required(values, "Records").flatMap { _ =>
      values.foldLeft[Either[LeagueError, Unit]](Right(())) { (checked, value) =>
        checked.flatMap(_ => required(value, "Record")).flatMap(_ => validate(value).map(_ => ()))
      }
    }
