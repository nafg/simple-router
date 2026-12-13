package simplerouter

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import simplerouter.syntax.{Any_->:, PathSegmentSyntax}

class PathTests extends AnyFunSuite with Matchers {
  test("parse matches the normalized location") {
    ("users" :/: Param[Int]).parse(Location("" :: "users" :: "3" :: Nil)) should equal(Some(3 ->: ()))
  }

  test("parse normalizes only the whole location, so an empty segment after the first is kept") {
    ("a" :/: Param[String] :/: "b").parse(Location("a" :: "" :: "b" :: Nil)) should equal(Some("" ->: ()))
  }
}
