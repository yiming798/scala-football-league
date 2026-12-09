import java.io.{ByteArrayOutputStream, PrintStream}
import java.nio.charset.StandardCharsets.UTF_8

/** Runs the stand-alone check programs and confirms that none of their checks was lost or failed. */
class LegacySuite extends munit.FunSuite:
  private def passedChecks(run: => Unit): Int =
    val buffer = new ByteArrayOutputStream()
    val output = new PrintStream(buffer, true, UTF_8)
    try scala.Console.withOut(output)(run)
    finally output.close()
    buffer.toString(UTF_8).linesIterator.count(_.startsWith("[PASS]"))

  test("original CSV parser checks") { assertEquals(passedChecks(csvParserTest()), 40) }
  test("original entity parser checks") { assertEquals(passedChecks(entityParserTest()), 23) }
  test("original smart-constructor boundary checks") { assertEquals(passedChecks(validationTest()), 25) }
  test("original data-loader checks including all real accounts") {
    assertEquals(passedChecks(dataLoaderTest()), 35)
  }
