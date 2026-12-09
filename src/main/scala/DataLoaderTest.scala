import CheckReport.{Check, Group}
import io.*
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import model.*
import validation.*

/** Checks for DataLoader: result collection, the real data files and damaged or missing files. */
object DataLoaderChecks:
  private val firstError = LeagueError.InvalidInt("abc")
  private val secondError = LeagueError.InvalidInt("xyz")

  def groups: List[Group] = List(
    "collectResults" -> collectedResults,
    "Real CSV Files" -> realFiles,
    "File Read Error" -> missingFile,
    "Mixed CSV Records" -> mixedRecords,
    "Empty File" -> emptyFile
  )

  private def collectedResults: List[Check] =
    val allValid = DataLoader.collectResults(List(Right(1), Right(2), Right(3)))
    val mixed = DataLoader.collectResults(List(Right(1), Left(firstError), Right(3), Left(secondError)))
    val allInvalid = DataLoader.collectResults[Int](List(Left(firstError), Left(secondError)))
    val empty = DataLoader.collectResults[Int](Nil)
    List(
      ("All valid records", allValid.validRecords == List(1, 2, 3)),
      ("No errors", allValid.errors.isEmpty),
      ("Keep valid records", mixed.validRecords == List(1, 3)),
      ("Keep all errors", mixed.errors == List(firstError, secondError)),
      ("All records invalid", allInvalid.validRecords.isEmpty),
      ("Keep errors when all records invalid", allInvalid.errors == List(firstError, secondError)),
      ("Empty input", empty.validRecords.isEmpty && empty.errors.isEmpty)
    )

  private def realFiles: List[Check] =
    fileChecks("Teams", DataLoader.loadTeams(), Some(10)) ++
      fileChecks("Players", DataLoader.loadPlayers(), None) ++
      fileChecks("Users", DataLoader.loadUsers(), Some(17)) ++
      fileChecks("Fixtures", DataLoader.loadFixtures(), Some(90)) ++
      fileChecks("Results", DataLoader.loadResults(), Some(45)) ++
      fileChecks("Events", DataLoader.loadEvents(), None)

  // A file without a known size only has to contain at least one record.
  private def fileChecks[A](
    name: String,
    result: Either[LeagueError, LoadResult[A]],
    expectedCount: Option[Int]
  ): List[Check] =
    result match
      case Right(data) =>
        val records = data.validRecords.size
        List(
          (s"$name - readable", true),
          (s"$name - no parsing errors (${data.errors.size} found)", data.errors.isEmpty),
          (s"$name - record count ($records loaded)", expectedCount.fold(records > 0)(_ == records))
        )
      case Left(error) =>
        List("readable", "no parsing errors", "record count").map(label => (s"$name - $label: $error", false))

  private def missingFile: List[Check] =
    val directory = Files.createTempDirectory("league-missing-test")
    try
      val result = DataLoader.loadFile(directory.resolve("missing.csv").toString, CsvParser.parseTeam)
      List(("Missing file returns Left", result.isLeft))
    finally Files.deleteIfExists(directory)

  private def withTempFile[A](prefix: String, lines: List[String])(use: Path => A): A =
    val file = Files.createTempFile(prefix, ".csv")
    try
      Files.write(file, lines.mkString("\n").getBytes(UTF_8))
      use(file)
    finally Files.deleteIfExists(file)

  private def mixedRecords: List[Check] =
    val lines = List(
      "P0001,T001,Tom,2005-06-15,Forward,7",
      "P0002,T001,Jack,2004-03-12,Defender,100",
      "P0003,T002,David,2003-08-20,Midfielder,8",
      "P0004,T002,John,invalid-date,Forward,9",
      "P0005,T002,Peter,2005-01-01,Goalkeeper,1"
    )
    withTempFile("league-player-test", lines) { file =>
      val result = DataLoader.loadFile(file.toString, CsvParser.parsePlayer)
      val retained = List(PlayerId("P0001"), PlayerId("P0003"), PlayerId("P0005"))
      List(
        ("Mixed file returns Right", result.isRight),
        ("Three valid players retained", result.exists(_.validRecords.size == 3)),
        ("Two errors retained", result.exists(_.errors.size == 2)),
        ("Correct players retained in order", result.exists(_.validRecords.map(_.playerId) == retained)),
        ("Invalid shirt number reported",
          result.exists(_.errors.contains(LeagueError.InvalidPlayerNumber(100)))),
        ("Invalid date reported",
          result.exists(_.errors.contains(LeagueError.InvalidDate("invalid-date"))))
      )
    }

  private def emptyFile: List[Check] =
    withTempFile("league-empty-test", Nil) { file =>
      val result = DataLoader.loadFile(file.toString, CsvParser.parsePlayer)
      List(
        ("Empty file returns Right", result.isRight),
        ("Empty file has no records", result.exists(_.validRecords.isEmpty)),
        ("Empty file has no parsing errors", result.exists(_.errors.isEmpty))
      )
    }

@main def dataLoaderTest(): Unit = CheckReport.run("DATA LOADER", DataLoaderChecks.groups)
