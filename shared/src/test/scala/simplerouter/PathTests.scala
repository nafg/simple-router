package simplerouter

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import simplerouter.syntax.{->:, Any_->:, PathSegmentSyntax}

class PathTests extends AnyFunSuite with Matchers {
  test("parse matches the normalized location") {
    ("users" :/: Param[Int]).parse(Location("" :: "users" :: "3" :: Nil)) should equal(Some(3 ->: ()))
  }

  test("parse normalizes only the whole location, so an empty segment after the first is kept") {
    ("a" :/: Param[String] :/: "b").parse(Location("a" :: "" :: "b" :: Nil)) should equal(Some("" ->: ()))
  }

  test("xmap converts a path's value both ways") {
    case class Page(number: Option[Int], tags: List[String])
    val page  = "list" :/: (Param[Int]("page") :&: Param.repeatable[String]("tag"))
      .xmap { case n ->: tags ->: () => Page(n, tags) }(p => p.number ->: p.tags ->: ())
    val value = Page(Some(2), List("a", "b"))
    page.parse(page.build(value)) should equal(Some(value))
  }

  test("xmapPartial doesn't match a location whose value it maps to None") {
    val even = ("n" :/: Param[Int]).xmapPartial { case n ->: () => Some(n).filter(_ % 2 == 0) }(_ ->: ())
    even.parse(Location("n" :: "3" :: Nil)) should equal(None)
  }

  test("A mapped path after a literal keeps an empty segment") {
    val mapped = "a" :/: (Param[String] :/: "b").xmap(identity)(identity)
    mapped.parse(Location("a" :: "" :: "b" :: Nil)) should equal(Some("" ->: ()))
  }
}
