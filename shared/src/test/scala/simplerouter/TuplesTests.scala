package simplerouter

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import simplerouter.syntax.->:

class TuplesTests extends AnyFunSuite with Matchers {
  test("A TupleConcat matches a concatenated value as its two parts") {
    val prefix = "users" :/: Param[Long]
    val tail   = "posts" :&: Param[Int]("page")
    val concat = implicitly[TupleConcat[Long ->: Unit, Option[Int] ->: Unit, Long ->: Option[Int] ->: Unit]]
    val route  = (prefix ++ tail) >>* { case concat(id ->: (), page ->: ()) => (id, page) }
    route.run(Location("users" :: "42" :: "posts" :: Nil, List("page" -> "2"))) should equal((42L, Some(2)))
  }
}
