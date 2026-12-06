package io

import core.League
import model.*
import validation.LeagueError

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{AtomicMoveNotSupportedException, Files, LinkOption, Path, StandardCopyOption}
import scala.collection.mutable.ListBuffer
import scala.util.Try
import scala.util.control.NonFatal

object DataWriter {
  private case class CsvFile(name: String, rows: List[List[String]])
  private case class StagedFile(target: Path, staged: Path, backup: Option[Path])
  private val seasonFiles = List("fixtures.csv", "results.csv", "events.csv")
  private val noFollow = LinkOption.NOFOLLOW_LINKS

  def saveLeague(league: League, dataDirectory: Path): Either[LeagueError, Unit] =
    for
      files <- prepare(league)
      _ <- preflight(dataDirectory, files.map(_.name))
      _ <- saveFiles(files, dataDirectory)
    yield ()

  def saveLeague(loaded: LeagueLoadResult, dataDirectory: Path): Either[LeagueError, Unit] =
    if loaded.errors.nonEmpty then
      Left(LeagueError.InvalidOperation("Cannot save a league loaded with errors"))
    else saveLeague(loaded.league, dataDirectory)

  def saveNewSeason(nextLeague: League, dataDirectory: Path, archiveRoot: Path,
                    seasonName: String): Either[LeagueError, Path] =
    for
      _ <- Either.cond(seasonName != null && seasonName.matches("[0-9]{4}-[0-9]{2}"), (),
        LeagueError.InvalidInput("Season name must have the form YYYY-YY"))
      _ <- prepare(nextLeague)
      archive <- archiveSeason(dataDirectory, archiveRoot, seasonName)
      saved <- saveLeague(nextLeague, dataDirectory) match
        case Right(_) => Right(archive)
        case Left(error) =>
          // Keep recovery copies if an exceptional rollback failure left season data changed.
          if archiveMatches(dataDirectory, archive) then
            cleanup(archive, seasonFiles) match
              case Some(problem) => Left(LeagueError.FileWriteError(archive.toString,
                s"Save failed; archive cleanup failed: ${problem.getMessage}"))
              case None => Left(error)
          else Left(error)
    yield saved

  private def prepare(league: League): Either[LeagueError, List[CsvFile]] =
    for
      validated <- League.fromRecords(league.players.values.toList, league.teams.values.toList,
        league.fixtures.values.toList, league.users.values.toList, league.results.values.toList,
        league.events.values.flatten.toList)
      _ <- Either.cond(league.players == validated.players && league.teams == validated.teams &&
        league.fixtures == validated.fixtures && league.users == validated.users &&
        league.results == validated.results && league.events.forall { case (id, events) =>
          league.fixtures.contains(id) && events.forall(_.id == id)
        }, (), LeagueError.InvalidInput("League map keys must match their records"))
      files = List(playerFile(league), teamFile(league), fixtureFile(league),
        resultFile(league), staffFile(league), eventFile(league))
      _ <- Either.cond(files.forall(safeFile), (),
        LeagueError.InvalidInput("CSV fields must not be blank or contain commas or line breaks (except hash commas)"))
    yield files

  private def safeFile(file: CsvFile): Boolean =
    file.rows.forall(_.zipWithIndex.forall { case (field, index) =>
      val optionalTeam = file.name == "staff.csv" && index == 3 && field == ""
      val hash = file.name == "staff.csv" && index == 4
      field != null && (optionalTeam || !field.isBlank) &&
        !field.exists(c => c == '\r' || c == '\n' || c == '\u0000' || (c == ',' && !hash))
    })

  private def playerFile(league: League): CsvFile =
    CsvFile("players.csv", league.players.values.toList.sortBy(_.playerId.value).map(p =>
      List(p.playerId.value, p.teamId.value, p.name, p.dateOfBirth.toString,
        p.position.toString, p.shirtNumber.toString)))

  private def teamFile(league: League): CsvFile =
    CsvFile("teams.csv", league.teams.values.toList.sortBy(_.id.value).map(t =>
      List(t.id.value, t.name, t.homeGround, t.foundedYear.toString)))

  private def fixtureFile(league: League): CsvFile =
    CsvFile("fixtures.csv", league.fixtures.values.toList.sortBy(_.id.value).map(f =>
      List(f.id.value, f.round.toString, f.kickOff.toString, f.homeTeamId.value,
        f.awayTeamId.value, f.refereeId.value, f.status.toString)))

  private def resultFile(league: League): CsvFile =
    CsvFile("results.csv", league.results.values.toList.sortBy(_.id.value).map(r =>
      List(r.id.value, r.homeGoals.toString, r.awayGoals.toString, r.recordedBy.value, r.time.toString)))

  private def staffFile(league: League): CsvFile =
    CsvFile("staff.csv", league.users.values.toList.sortBy(_.id.value).map { u =>
      val role = u.role match
        case Role.Admin => "Administrator"
        case Role.Manager => "TeamManager"
        case Role.Referee => "Referee"
      List(u.id.value, u.name, role, u.team.fold("")(_.value), u.passwordHash)
    })

  private def eventFile(league: League): CsvFile =
    CsvFile("events.csv", league.events.values.flatten.toList
      .sortBy(e => (e.id.value, e.minute, e.teamId.value, e.playerId.value, e.eventType.toString))
      .map(e => List(e.id.value, e.minute.toString, e.teamId.value, e.playerId.value, e.eventType.toString)))

  private def writing[A](path: Path)(body: => A): Either[LeagueError, A] =
    Try(body).toEither.left.map(e => LeagueError.FileWriteError(path.toString,
      Option(e.getMessage).getOrElse(e.getClass.getSimpleName)))

  private def preflight(directory: Path, names: List[String]): Either[LeagueError, Unit] =
    writing(directory) {
      require(Files.isDirectory(directory, noFollow) && Files.isWritable(directory),
        "Data directory must exist and be writable")
      names.foreach { name =>
        val target = directory.resolve(name)
        require(!Files.exists(target, noFollow) ||
          (Files.isRegularFile(target, noFollow) && Files.isWritable(target)),
          s"CSV destination must be a writable regular file: $name")
      }
    }

  private def saveFiles(files: List[CsvFile], directory: Path): Either[LeagueError, Unit] =
    writing(directory)(Files.createTempDirectory(directory, ".league-save-")).flatMap { temporary =>
      val changed = ListBuffer.empty[StagedFile]
      val ownedNames = files.flatMap(f => List(s"${f.name}.new", s"${f.name}.bak"))
      var recoveryNeeded = false
      val outcome = try
        val staged = files.map(file => stage(file, directory, temporary))
        staged.foreach { file =>
          if file.backup.nonEmpty then changed += file
          replace(file.staged, file.target, file.backup.nonEmpty)
          if file.backup.isEmpty then changed += file
        }
        Right(())
      catch
        case NonFatal(error) =>
          recoveryNeeded = rollback(changed.toList.reverse).nonEmpty
          val recovery = if !recoveryNeeded then "" else
            s"; rollback incomplete, recovery files retained at $temporary"
          Left(LeagueError.FileWriteError(directory.toString, s"${error.getMessage}$recovery"))
      // If rollback failed, never delete the only remaining backup of an original file.
      if !recoveryNeeded then cleanup(temporary, ownedNames)
      outcome
    }

  private def stage(file: CsvFile, directory: Path, temporary: Path): StagedFile =
    val target = directory.resolve(file.name)
    val staged = temporary.resolve(s"${file.name}.new")
    val content = file.rows.map(_.mkString(",")).mkString("", "\n", if file.rows.isEmpty then "" else "\n")
    Files.writeString(staged, content, UTF_8)
    val backup = Option.when(Files.exists(target, noFollow))(temporary.resolve(s"${file.name}.bak"))
    backup.foreach(path => Files.copy(target, path))
    StagedFile(target, staged, backup)

  private def replace(source: Path, target: Path, existed: Boolean): Unit =
    if !existed then Files.move(source, target)
    else
      try Files.move(source, target, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
      catch
        case _: AtomicMoveNotSupportedException =>
          Files.move(source, target, StandardCopyOption.REPLACE_EXISTING)
    ()

  private def rollback(files: List[StagedFile]): List[Throwable] =
    files.flatMap { file =>
      Try {
        file.backup match
          case Some(backup) => Files.copy(backup, file.target, StandardCopyOption.REPLACE_EXISTING)
          case None => Files.deleteIfExists(file.target)
      }.failed.toOption
    }

  private def cleanup(directory: Path, ownedNames: List[String]): Option[Throwable] =
    // Only known files in the directory created by this call are owned by this writer.
    val failures = ownedNames.flatMap(name => Try(Files.deleteIfExists(directory.resolve(name))).failed.toOption)
    val directoryFailure = Try(Files.deleteIfExists(directory)).failed.toOption
    failures.headOption.orElse(directoryFailure)

  private def archiveSeason(directory: Path, root: Path, seasonName: String): Either[LeagueError, Path] =
    val destination = root.resolve(seasonName)
    for
      _ <- writing(destination) {
        require(!Files.exists(destination, noFollow), "Season archive already exists")
        require(!Files.exists(root, noFollow) || Files.isDirectory(root, noFollow),
          "Archive root must be a directory")
        seasonFiles.foreach(name => require(Files.isRegularFile(directory.resolve(name), noFollow),
          s"Season source must be a regular file: $name"))
        Files.createDirectories(root)
      }
      _ <- writing(destination)(Files.createDirectory(destination))
      archive <- writing(destination) {
        seasonFiles.foreach(name => Files.copy(directory.resolve(name), destination.resolve(name)))
        destination
      }.left.map { error =>
        cleanup(destination, seasonFiles) match
          case None => error
          case Some(problem) => LeagueError.FileWriteError(destination.toString,
            s"Archive failed; cleanup failed: ${problem.getMessage}")
      }
    yield archive

  private def archiveMatches(directory: Path, archive: Path): Boolean =
    Try(seasonFiles.forall(name => Files.mismatch(directory.resolve(name), archive.resolve(name)) == -1L))
      .getOrElse(false)
}
