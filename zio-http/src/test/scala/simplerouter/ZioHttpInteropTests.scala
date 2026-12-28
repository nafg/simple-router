package simplerouter

import simplerouter.syntax.*
import zio.*
import zio.test.*

object ZioHttpInteropTests extends ZIOSpecDefault {
  override def spec: Spec[TestEnvironment & Scope, Any] =
    suite("ZioHttpInterop")(
      suite("locationToUrl")(
        test("a location with an empty segment inside its path is rejected, not turned into another location's URL") {
          val location = ("user" :/: Param[String] :/: "edit").construct("")
          for (exit <- ZIO.attempt(ZioHttpInterop.locationToUrl(location)).exit)
            yield assert(exit)(Assertion.fails(Assertion.isSubtype[IllegalArgumentException](Assertion.anything)))
        },
        test("the path's dots and leading empty segments are resolved, as Location.toUrl does") {
          val location = Location(List("", "a", "..", "b"))
          assertTrue(ZioHttpInterop.locationToUrl(location).encode == location.toUrl)
        },
        test("every value of a repeated query parameter is kept, including empty ones") {
          val location = Location(List("search"), List("tag" -> "a", "tag" -> "", "tag" -> "b"))
          assertTrue(ZioHttpInterop.locationToUrl(location).queryParams.getAll("tag") == Chunk("a", "", "b"))
        }
      )
    )
}
