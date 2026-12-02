import io.CsvParser.{splitLine, splitStaffLine}
import io.DataLoader

@main def dataLoadingTest(): Unit =

  val result = DataLoader.readLines("data/teaams.csv")

  result match
    case scala.util.Success(lines) =>
      println(s"Total lines: ${lines.size}")
      lines.foreach(println)

    case scala.util.Failure(error) =>
      println(s"Error: ${error.getMessage}")

  println(splitLine("John,Doe,30,Engineer").mkString("Array(", ", ", ")"))
  println(splitStaffLine("M010,Aisling Silva,TeamManager,T10,example-hash,with,commas").mkString("Array(", ", ", ")"))