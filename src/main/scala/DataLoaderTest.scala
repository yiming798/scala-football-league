
import io.*
import model.*
import validation.*
import java.nio.file.Files
import java.nio.charset.StandardCharsets

@main def dataLoaderTest(): Unit =

  var passed = 0
  var failed = 0

  def check(name: String, condition: Boolean): Unit =
    if condition then
      passed += 1
      println(s"[PASS] $name")
    else
      failed += 1
      println(s"[FAIL] $name")

  // ====================================
  // 1. collectResults Tests
  // ====================================

  println("\n===== collectResults =====")

  val error1 = LeagueError.InvalidInt("abc")
  val error2 = LeagueError.InvalidInt("xyz")

  val allValid = DataLoader.collectResults(
    List(Right(1), Right(2), Right(3))
  )

  check("All valid records",
    allValid.validRecords == List(1, 2, 3))

  check("No errors",
    allValid.errors.isEmpty)

  val mixed = DataLoader.collectResults(
    List(Right(1), Left(error1), Right(3), Left(error2))
  )

  check("Keep valid records",
    mixed.validRecords == List(1, 3))

  check("Keep all errors",
    mixed.errors == List(error1, error2))

  val allInvalid = DataLoader.collectResults[Int](
    List(Left(error1), Left(error2))
  )

  check("All records invalid",
    allInvalid.validRecords.isEmpty)

  check("Keep errors when all records invalid",
    allInvalid.errors == List(error1, error2))

  val empty = DataLoader.collectResults[Int](Nil)

  check("Empty input",
    empty.validRecords.isEmpty && empty.errors.isEmpty)


  // ====================================
  // 2. Real CSV File Tests
  // ====================================

  println("\n===== Real CSV Files =====")

  def checkFile[A](
                    name: String,
                    result: Either[LeagueError, LoadResult[A]],
                    expectedCount: Option[Int] = None
                  ): Unit =

    result match
      case Right(data) =>
        check(s"$name - readable", true)

        check(s"$name - no parsing errors",
          data.errors.isEmpty)

        check(s"$name - record count",
          expectedCount match
            case Some(count) =>
              data.validRecords.size == count
            case None =>
              data.validRecords.nonEmpty
        )

        println(s"  Records: ${data.validRecords.size}")
        println(s"  Errors:  ${data.errors.size}")

        data.errors.foreach(error =>
          println(s"  Error: $error")
        )

      case Left(error) =>
        check(s"$name - readable", false)
        check(s"$name - no parsing errors", false)
        check(s"$name - record count", false)

        println(s"  File error: $error")


  checkFile(
    "Teams",
    DataLoader.loadTeams(),
    Some(10)
  )

  checkFile(
    "Players",
    DataLoader.loadPlayers()
  )

  checkFile(
    "Users",
    DataLoader.loadUsers(),
    Some(17)
  )

  checkFile(
    "Fixtures",
    DataLoader.loadFixtures(),
    Some(90)
  )

  checkFile(
    "Results",
    DataLoader.loadResults(),
    Some(45)
  )

  checkFile(
    "Events",
    DataLoader.loadEvents()
  )


  // ====================================
  // 3. Invalid File Path
  // ====================================

  println("\n===== File Read Error =====")

  val missingPath =
    Files.createTempDirectory("league-missing-test")
      .resolve("missing.csv")

  try
    val missingFile = DataLoader.loadFile(
      missingPath.toString,
      CsvParser.parseTeam
    )

    check("Missing file returns Left",
      missingFile.isLeft)

  finally
    Files.deleteIfExists(missingPath.getParent)


  // ====================================
  // 4. Mixed Valid and Invalid CSV
  // ====================================

  println("\n===== Mixed CSV Records =====")

  val tempFile =
    Files.createTempFile("league-player-test", ".csv")

  try
    val content = List(
      "P0001,T001,Tom,2005-06-15,Forward,7",
      "P0002,T001,Jack,2004-03-12,Defender,100",
      "P0003,T002,David,2003-08-20,Midfielder,8",
      "P0004,T002,John,invalid-date,Forward,9",
      "P0005,T002,Peter,2005-01-01,Goalkeeper,1"
    ).mkString("\n")

    Files.write(
      tempFile,
      content.getBytes(StandardCharsets.UTF_8)
    )

    val result = DataLoader.loadFile(
      tempFile.toString,
      CsvParser.parsePlayer
    )

    check("Mixed file returns Right",
      result.isRight)

    check("Three valid players retained",
      result.exists(_.validRecords.size == 3))

    check("Two errors retained",
      result.exists(_.errors.size == 2))

    check("Correct players retained in order",
      result.exists(data =>
        data.validRecords.map(_.playerId) ==
          List(
            PlayerId("P0001"),
            PlayerId("P0003"),
            PlayerId("P0005")
          )
      )
    )

    check("Invalid shirt number reported",
      result.exists(_.errors.contains(
        LeagueError.InvalidPlayerNumber(100)
      )))

    check("Invalid date reported",
      result.exists(_.errors.contains(
        LeagueError.InvalidDate("invalid-date")
      )))

    result.foreach(data =>
      println(s"  Valid players: ${data.validRecords.size}")
      println(s"  Errors: ${data.errors}")
    )

  finally
    Files.deleteIfExists(tempFile)


  // ====================================
  // 5. Empty File
  // ====================================

  println("\n===== Empty File =====")

  val emptyFile =
    Files.createTempFile("league-empty-test", ".csv")

  try
    val result = DataLoader.loadFile(
      emptyFile.toString,
      CsvParser.parsePlayer
    )

    check("Empty file returns Right",
      result.isRight)

    check("Empty file has no records",
      result.exists(_.validRecords.isEmpty))

    check("Empty file has no parsing errors",
      result.exists(_.errors.isEmpty))

  finally
    Files.deleteIfExists(emptyFile)


  // ====================================
  // Test Summary
  // ====================================

  println("\n================================")
  println("     DATA LOADER TEST SUMMARY")
  println("================================")
  println(s"Total:  ${passed + failed}")
  println(s"Passed: $passed")
  println(s"Failed: $failed")
  println("================================")

  assert(failed == 0, s"$failed tests failed")
