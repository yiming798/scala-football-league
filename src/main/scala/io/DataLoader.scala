package io
import scala.io.Source
import scala.util.{Try, Using}
object DataLoader {
  def readLines(path: String): Try[List[String]] =
    Using(Source.fromFile(path)) {
      source => source.getLines().toList
    }


}
