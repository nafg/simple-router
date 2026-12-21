package simplerouter

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import simplerouter.syntax.Any_->:

class ParamTests extends AnyFunSuite with Matchers {
  test("A strict repeatable query parameter doesn't match a location with an occurrence that doesn't parse") {
    val strict = "test" :&: Param.repeatableStrict[Int]("n")
    strict.parse(Location("test" :: Nil, List("n" -> "1", "n" -> "2"))) should equal(Some(List(1, 2) ->: ()))
    strict.parse(Location("test" :: Nil, List("n" -> "1", "n" -> "a"))) should equal(None)
  }
}
