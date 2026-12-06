package cli

import app.Application
import model.*
import validation.{ErrorMessages, LeagueError}

import java.time.{DayOfWeek, LocalDate, LocalDateTime, Month, Year}
import java.time.format.DateTimeFormatter
import java.util.Locale

object ConsoleApp:
  def run(application: Application): Unit =
    val console = Option(System.console())
    var fallbackNoticeShown = false
    def password(): Option[String] = console match
      case Some(terminal) =>
        Option(terminal.readPassword()).map { characters =>
          try new String(characters)
          finally java.util.Arrays.fill(characters, '\u0000')
        }
      case None =>
        if !fallbackNoticeShown then
          println("No secure console is available; password input will be visible in this terminal.")
          fallbackNoticeShown = true
        Option(scala.io.StdIn.readLine())

    run(application, () => Option(scala.io.StdIn.readLine()),
      text => { print(text); scala.Console.out.flush() }, () => password())

  def run(
      application: Application,
      readLine: () => Option[String],
      write: String => Unit,
      readPassword: () => Option[String]
  ): Unit =
    new Session(application, new Prompts(readLine, write, readPassword)).run()

  private class Session(application: Application, ui: Prompts):
    private val kickOffFormat = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm")
    private var failedPasswords = 0

    def run(): Unit =
      ui.say("Welcome to the Riverside Football League.")
      ui.say("Enter back or cancel to leave a form, or exit to close the application.")
      while !ui.stopped do
        signIn().foreach(showMenu)
      ui.say("Goodbye.")

    private def signIn(): Option[User] =
      ui.say("\nSign in")
      ui.ask("User ID:") { input =>
        application.snapshot.findUser(UserId(identifier(input))).toRight("Unknown user ID. Please try again.")
      }.flatMap(checkPassword)

    private def checkPassword(user: User): Option[User] =
      var authenticated: Option[User] = None
      var cancelled = false
      while failedPasswords < 3 && authenticated.isEmpty && !cancelled && !ui.stopped do
        ui.password() match
          case None => cancelled = true
          case Some(password) =>
            application.authenticate(user.id.value, password) match
              case Right(account) =>
                failedPasswords = 0
                authenticated = Some(account)
              case Left(error) =>
                failedPasswords += 1
                showError(error)
                if failedPasswords < 3 then ui.say(s"${3 - failedPasswords} password attempt(s) remaining.")
      if failedPasswords == 3 then
        ui.say("Three unsuccessful password attempts. The application will now close.")
        ui.stop()
      authenticated

    private def menuOptions(user: User): List[(String, String)] =
      val common = List(
        "1" -> "League table",
        "2" -> "Fixtures by round",
        "3" -> "Fixtures by team",
        "4" -> "Top scorers"
      )
      val roleOptions = user.role match
        case Role.Manager => List("5" -> "My squad", "6" -> "Register player")
        case Role.Referee => List("5" -> "My fixtures", "6" -> "Record result")
        case Role.Admin => List("5" -> "Start new season")
      common ++ roleOptions ++ List("9" -> "Logout", "0" -> "Exit")

    private def showMenu(user: User): Unit =
      ui.say(s"Signed in as ${user.name} (${user.role}).")
      var loggedIn = true
      val options = menuOptions(user)
      while loggedIn && !ui.stopped do
        ui.say(s"\n${application.seasonName} season - ${user.role} menu")
        options.foreach { case (key, label) => ui.say(s"$key. $label") }
        ui.ask("Choose an option:") { input =>
          val key = if input.equalsIgnoreCase("logout") then "9" else input
          Either.cond(options.exists(_._1 == key), key, "Invalid menu option. Choose one of the listed numbers.")
        } match
          case Some("0") => ui.stop()
          case Some("9") =>
            loggedIn = false
            ui.say("Logged out.")
          case Some("1") => showLeagueTable()
          case Some("2") => fixturesByRound()
          case Some("3") => fixturesByTeam()
          case Some("4") => showScorers()
          case Some(choice) => roleAction(user, choice)
          case None => ()

    private def roleAction(user: User, choice: String): Unit =
      (user.role, choice) match
        case (Role.Manager, "5") => withManagerTeam(user)(showSquad)
        case (Role.Manager, "6") => withManagerTeam(user)(teamId => registerPlayer(user, teamId))
        case (Role.Referee, "5") => withRefereeFixtures(user)(fixtures => showFixtures("My fixtures", fixtures))
        case (Role.Referee, "6") => recordResult(user)
        case (Role.Admin, "5") => startSeason(user)
        case _ => ui.say("This option is not available for your role.")

    private def showLeagueTable(): Unit =
      ui.say("\nLeague table")
      val rows = application.snapshot.leagueTable.zipWithIndex.map { case (entry, index) =>
        val stats = entry.stats
        List((index + 1).toString, entry.team.name, stats.played.toString, stats.won.toString,
          stats.drawn.toString, stats.lost.toString, stats.goalsFor.toString, stats.goalsAgainst.toString,
          stats.goalDifference.toString, stats.points.toString)
      }
      ui.table(List("Pos", "Team", "P", "W", "D", "L", "GF", "GA", "GD", "Pts"), rows,
        Set(0, 2, 3, 4, 5, 6, 7, 8, 9))

    private def showScorers(): Unit =
      ui.say("\nTop scorers (own goals excluded)")
      val rows = application.snapshot.topScorers.zipWithIndex.map { case (entry, index) =>
        List((index + 1).toString, entry.player.name, teamName(entry.player.teamId), entry.score.toString)
      }
      ui.table(List("Pos", "Player", "Team", "Goals"), rows, Set(0, 3))

    private def fixturesByRound(): Unit =
      ui.integer("Round (1-18):", 1, 18).foreach { round =>
        showFixtures(s"Fixtures - round $round", application.snapshot.fixturesByRound(round))
      }

    private def fixturesByTeam(): Unit =
      val teams = application.snapshot.teams.values.toList.sortBy(_.id.value)
      ui.table(List("Team ID", "Team"), teams.map(team => List(team.id.value, team.name)))
      ui.ask("Team ID:") { input =>
        application.snapshot.findTeam(TeamId(identifier(input))).toRight("Unknown team ID. Choose a listed team.")
      }.foreach(team => showFixtures(s"Fixtures - ${team.name}", application.snapshot.fixturesByTeam(team.id)))

    private def showFixtures(title: String, fixtures: List[Fixture]): Unit =
      ui.say(s"\n$title")
      val rows = fixtures.sortBy(f => (f.kickOff, f.round, f.id.value)).map { fixture =>
        val score = application.snapshot.findResult(fixture.id)
          .map(result => s"${result.homeGoals}:${result.awayGoals}").getOrElse("-")
        val referee = application.snapshot.findUser(fixture.refereeId)
          .map(_.name).getOrElse(fixture.refereeId.value)
        val ground = application.snapshot.findTeam(fixture.homeTeamId).map(_.homeGround).getOrElse("-")
        List(fixture.id.value, fixture.round.toString, fixture.kickOff.format(kickOffFormat),
          teamName(fixture.homeTeamId), teamName(fixture.awayTeamId), ground, referee,
          fixture.status.toString, score)
      }
      ui.table(List("Fixture", "Round", "Kick-off", "Home", "Away", "Ground", "Referee", "Status", "Score"), rows)

    private def withManagerTeam(user: User)(action: TeamId => Unit): Unit =
      application.snapshot.managerTeam(user.id) match
        case Left(error) => showError(error)
        case Right(teamId) => action(teamId)

    private def withRefereeFixtures(user: User)(action: List[Fixture] => Unit): Unit =
      application.snapshot.refereeFixtures(user.id) match
        case Left(error) => showError(error)
        case Right(fixtures) => action(fixtures)

    private def showSquad(teamId: TeamId): Unit =
      ui.say(s"\nMy squad - ${teamName(teamId)}")
      val rows = application.snapshot.playersByTeam(teamId).map { player =>
        List(player.playerId.value, player.shirtNumber.toString, player.name, player.dateOfBirth.toString,
          player.position.toString, application.snapshot.playerGoals(player.playerId).toString)
      }
      ui.table(List("Player ID", "Shirt", "Player", "Date of birth", "Position", "Goals"), rows, Set(1, 5))
      val form = application.snapshot.teamForm(teamId).map {
        case MatchOutcome.Win => "W"
        case MatchOutcome.Draw => "D"
        case MatchOutcome.Loss => "L"
      }
      ui.say(s"Form (oldest to newest; W=Win, D=Draw, L=Loss): ${if form.isEmpty then "No played matches" else form.mkString(" ")}")
      val next = application.snapshot.fixturesByTeam(teamId)
        .filter(_.status == FixtureStatus.Scheduled).sortBy(f => (f.kickOff, f.id.value)).headOption
      next match
        case Some(fixture) => showFixtures("Next scheduled fixture", List(fixture))
        case None => ui.say("No next scheduled fixture.")

    private def registerPlayer(user: User, teamId: TeamId): Unit =
      retryOperation(() => registration(user, teamId)) { _ =>
        ui.say("Player registered and saved successfully.")
      }

    private def registration(user: User, teamId: TeamId): Option[Either[LeagueError, Unit]] =
      ui.say(s"\nRegister player for ${teamName(teamId)} (your team)")
      for
        name <- ui.ask("Player name:") { input =>
          validation.Validation.name(input).left.map(ErrorMessages.text).map(_ => input)
        }
        birthDate <- ui.date("Date of birth (YYYY-MM-DD; not in the future):")
        position <- ui.enumValue("Position", Position.values.toList)
        number <- ui.ask("Shirt number (1-99):") { input =>
          for
            value <- ui.parseInteger(input, 1, 99)
            _ <- Either.cond(!application.snapshot.playersByTeam(teamId).exists(_.shirtNumber == value), (),
              "That shirt number is already in use by your team. Choose another number.")
          yield value
        }
      yield application.register(user.id, teamId, name, birthDate, position, number)

    private def recordResult(user: User): Unit =
      retryOperation(() => resultEntry(user)) { _ =>
        ui.say("Result and goal events saved successfully.")
      }

    private def resultEntry(user: User): Option[Either[LeagueError, Unit]] =
      application.snapshot.refereeFixtures(user.id) match
        case Left(error) =>
          showError(error)
          None
        case Right(fixtures) =>
          val now = application.now
          val eligible = fixtures.filter(f => f.status == FixtureStatus.Scheduled && f.kickOff.isBefore(now))
          if eligible.isEmpty then
            ui.say("No eligible fixtures: only your assigned, scheduled fixtures whose kick-off has passed can be recorded.")
            None
          else
            showFixtures("Eligible fixtures to record", eligible)
            for
              fixture <- ui.ask("Fixture ID:") { input =>
                eligible.find(_.id.value == identifier(input))
                  .toRight("Choose an eligible fixture ID from the list (assigned, scheduled and already kicked off).")
              }
              homeGoals <- ui.integer(s"Home goals - ${teamName(fixture.homeTeamId)}:", 0, Int.MaxValue)
              awayGoals <- ui.integer(s"Away goals - ${teamName(fixture.awayTeamId)}:", 0, Int.MaxValue)
              events <- goalEvents(fixture, homeGoals.toLong + awayGoals.toLong)
            yield application.record(user.id, fixture.id, homeGoals, awayGoals, events)

    private def goalEvents(fixture: Fixture, count: Long): Option[List[MatchEvent]] =
      val players = application.snapshot.playersByTeam(fixture.homeTeamId) ++
        application.snapshot.playersByTeam(fixture.awayTeamId)
      if count > 0 && players.isEmpty then
        ui.say("There are no participating players available for goal events.")
        None
      else
        if count > 0 then
          ui.say("Enter one event per goal. OwnGoal credits the opposing team; choose the player who scored the own goal.")
          ui.table(List("Player ID", "Player", "Team", "Shirt"), players.map { player =>
            List(player.playerId.value, player.name, teamName(player.teamId), player.shirtNumber.toString)
          })
        val events = List.newBuilder[MatchEvent]
        var index = 0L
        var cancelled = false
        while index < count && !cancelled && !ui.stopped do
          ui.say(s"Goal event ${index + 1} of $count")
          goalEvent(fixture, players) match
            case Some(event) =>
              events += event
              index += 1
            case None => cancelled = true
        if cancelled || ui.stopped then None else Some(events.result())

    private def goalEvent(fixture: Fixture, players: List[Player]): Option[MatchEvent] =
      var event: Option[MatchEvent] = None
      var cancelled = false
      while event.isEmpty && !cancelled && !ui.stopped do
        val fields = for
          minute <- ui.integer("Goal minute (1-90):", 1, 90)
          player <- ui.ask("Scoring player ID:") { input =>
            players.find(_.playerId.value == identifier(input))
              .toRight("Choose a player ID from one of the two participating teams.")
          }
          eventType <- ui.enumValue("Event type", List(EventType.Goal, EventType.PenaltyGoal, EventType.OwnGoal))
        yield (minute, player, eventType)
        fields match
          case None => cancelled = true
          case Some((minute, player, eventType)) =>
            MatchEvent.create(fixture.id, minute, player.teamId, player.playerId, eventType) match
              case Right(value) => event = Some(value)
              case Left(error) => showError(error)
      event

    private def startSeason(user: User): Unit =
      retryOperation(() => seasonEntry(user)) { archive =>
        ui.say(s"New season saved. Previous season archived at: $archive")
      }

    private def seasonEntry(user: User): Option[Either[LeagueError, java.nio.file.Path]] =
      ui.say("\nStart new season")
      for
        firstSaturday <- ui.ask("First Saturday (YYYY-MM-DD):") { input =>
          ui.parseDate(input).flatMap { date =>
            Either.cond(date.getDayOfWeek == DayOfWeek.SATURDAY, date, "The first date must be a Saturday.")
          }
        }
        archiveName <- ui.ask(s"Archive year/name [${application.seasonName}]:") { input =>
          val name = if input.isEmpty then application.seasonName else input
          Either.cond(name.matches("[0-9]{4}-[0-9]{2}"), name,
            "Use a season name in YYYY-YY format, for example 2026-27; no paths.")
        }
        confirmed <- ui.confirm(s"Archive the current season as '$archiveName' and start fixtures on $firstSaturday? This replaces current fixtures, results and events.")
        if confirmed
      yield application.newSeason(user.id, firstSaturday, archiveName)

    private def retryOperation[A](operation: () => Option[Either[LeagueError, A]])(success: A => Unit): Unit =
      var finished = false
      while !finished && !ui.stopped do
        operation() match
          case None =>
            finished = true
            if !ui.stopped then ui.say("Operation cancelled.")
          case Some(Right(value)) =>
            success(value)
            finished = true
          case Some(Left(error)) =>
            showError(error)
            ui.say("Please try the operation again, or enter back to cancel.")

    private def teamName(id: TeamId): String =
      application.snapshot.findTeam(id).map(_.name).getOrElse(id.value)

    private def identifier(input: String): String = input.toUpperCase(Locale.ROOT)

    private def showError(error: LeagueError): Unit = ui.say(s"Error: ${ErrorMessages.text(error)}")

  private class Prompts(readLine: () => Option[String], write: String => Unit, readPassword: () => Option[String]):
    private var closed = false
    def stopped: Boolean = closed
    def stop(): Unit = closed = true
    def say(text: String): Unit = write(text + System.lineSeparator())

    private def input(prompt: String, read: () => Option[String], secret: Boolean = false): Option[String] =
      if closed then None
      else
        write(prompt + " ")
        read() match
          case None =>
            closed = true
            say("\nInput closed.")
            None
          case Some(raw) =>
            val value = if secret then raw else raw.trim
            value.toLowerCase(Locale.ROOT) match
              case "exit" | "quit" =>
                closed = true
                None
              case "back" | "cancel" => None
              case _ => Some(value)

    def password(): Option[String] = input("Password (back to cancel):", readPassword, secret = true)

    def ask[A](prompt: String)(parse: String => Either[String, A]): Option[A] =
      var answer: Option[A] = None
      var cancelled = false
      while answer.isEmpty && !cancelled && !closed do
        input(prompt, readLine) match
          case None => cancelled = true
          case Some(value) => parse(value) match
            case Right(parsed) => answer = Some(parsed)
            case Left(message) => say(message)
      answer

    def parseInteger(input: String, minimum: Int, maximum: Int): Either[String, Int] =
      input.toIntOption.filter(value => value >= minimum && value <= maximum)
        .toRight(s"Enter a whole number from $minimum to $maximum.")

    def integer(prompt: String, minimum: Int, maximum: Int): Option[Int] =
      ask(prompt)(parseInteger(_, minimum, maximum))

    def enumValue[A](label: String, values: List[A]): Option[A] =
      val choices = values.zipWithIndex.map { case (value, index) => s"${index + 1}=$value" }.mkString(", ")
      ask(s"$label ($choices):") { input =>
        values.find(_.toString.equalsIgnoreCase(input))
          .orElse(input.toIntOption.flatMap(number => values.lift(number - 1)))
          .toRight(s"Choose one of: $choices.")
      }

    def parseDate(input: String): Either[String, LocalDate] =
      val isoDate = "([0-9]{4})-([0-9]{2})-([0-9]{2})".r
      val date = input match
        case isoDate(yearText, monthText, dayText) =>
          for
            year <- yearText.toIntOption.filter(_ >= 1)
            month <- monthText.toIntOption.filter(value => value >= 1 && value <= 12)
            day <- dayText.toIntOption.filter(value => value >= 1 && value <= Month.of(month).length(Year.isLeap(year.toLong)))
          yield LocalDate.of(year, month, day)
        case _ => None
      date.toRight("Enter a valid date in YYYY-MM-DD format.")

    def date(prompt: String): Option[LocalDate] = ask(prompt)(parseDate)

    def confirm(message: String): Option[Boolean] =
      say(message)
      ask("Confirm? Type yes to proceed [no]:") { input =>
        input.toLowerCase(Locale.ROOT) match
          case "yes" | "y" => Right(true)
          case "" | "no" | "n" => Right(false)
          case _ => Left("Enter yes or no (or back to cancel).")
      }

    def table(headers: List[String], rows: List[List[String]], numericColumns: Set[Int] = Set.empty): Unit =
      val widths = headers.indices.map(index => (headers :: rows).map(_(index).length).max)
      def render(cells: List[String]): String = cells.zipWithIndex.map { case (cell, index) =>
        val padding = " " * (widths(index) - cell.length)
        if numericColumns.contains(index) then padding + cell else cell + padding
      }.mkString(" | ")
      say(render(headers))
      say(widths.map(width => "-" * width).mkString("-+-"))
      if rows.isEmpty then say("No records to display.")
      else rows.foreach(row => say(render(row)))
