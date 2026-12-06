import java.io.{ByteArrayOutputStream, PrintStream}

class LegacySuite extends munit.FunSuite:
  private def verify(run: => Unit): Unit =
    val buffer = new ByteArrayOutputStream()
    val output = new PrintStream(buffer)
    try scala.Console.withOut(output)(run)
    finally output.close()

  test("original CSV parser checks") { verify(csvParserTest()) }
  test("original entity parser checks") { verify(entityParserTest()) }
  test("original smart-constructor boundary checks") { verify(validationTest()) }
  test("original data-loader checks including all real accounts") { verify(dataLoaderTest()) }
