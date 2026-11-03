package simplerouter

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class LocationTests extends AnyFunSuite with Matchers {
  test("toUrl") {
    val loc = Location(List("p@th", "to&", "re/source"), List(("f#eld", "v@lue"), ("ke%", "value?")))
    loc.toUrl should equal("/p%40th/to%26/re%2Fsource?f%23eld=v%40lue&ke%25=value%3F")
  }

  test("toUrl encodes a space in a path segment as %20") {
    Location(List("a b")).toUrl should equal("/a%20b")
  }

  test("normalized resolves . and .. segments") {
    Location(List("a", ".", "b")).normalized.path should equal(List("a", "b"))
    Location(List("a", "..", "b")).normalized.path should equal(List("b"))
    Location(List("..", "a")).normalized.path should equal(List("a"))
  }

  test("normalized leaves a trailing slash for a trailing . or ..") {
    Location(List("a", "b", ".")).normalized.path should equal(List("a", "b", ""))
    Location(List("a", "b", "..")).normalized.path should equal(List("a", ""))
  }

  test("normalized drops leading empty segments, so the root is Nil") {
    Location(List("")).normalized.path should equal(Nil)
    Location(List("", "", "x")).normalized.path should equal(List("x"))
    Location(List("a", "..")).normalized.path should equal(Nil)
  }

  test("normalized keeps empty segments after the first") {
    Location(List("a", "", "b")).normalized.path should equal(List("a", "", "b"))
    Location(List("a", "")).normalized.path should equal(List("a", ""))
  }

  test("normalized returns the same instance when there is nothing to resolve") {
    val loc = Location(List("a", "", "b"))
    loc.normalized should be theSameInstanceAs loc
  }

  test("toUrl renders the normalized path, so it never starts with //") {
    Location(List("", "evil.example")).toUrl should equal("/evil.example")
    Location(List("a", "..", "b")).toUrl should equal("/b")
  }

  test("toUrl(base) appends toUrl to base") {
    Location(List("a b"), List("k" -> "v")).toUrl("https://example.com/app") should equal(
      "https://example.com/app/a%20b?k=v"
    )
    Location(Nil).toUrl("https://example.com") should equal("https://example.com/")
  }

  test("toUrl(base) drops one trailing / from base") {
    Location(List("a")).toUrl("https://example.com/") should equal("https://example.com/a")
    Location(List("a")).toUrl("https://example.com/app//") should equal("https://example.com/app//a")
  }

  test("toUrl(base) puts the base's query parameters first, as they are") {
    Location(List("users", "42"), List("tab" -> "posts")).toUrl("https://x.com/app?org=5") should
      equal("https://x.com/app/users/42?org=5&tab=posts")
    Location(List("a"), List("k" -> "v w")).toUrl("https://x.com/?q=a%20b&r") should
      equal("https://x.com/a?q=a%20b&r&k=v%20w")
    Location(List("a")).toUrl("https://x.com/app?org=5") should equal("https://x.com/app/a?org=5")
  }

  test("toUrl(base) drops one trailing / from the base's path, and an empty query") {
    Location(List("a"), List("k" -> "v")).toUrl("https://x.com/app/?org=5") should
      equal("https://x.com/app/a?org=5&k=v")
    Location(List("a"), List("k" -> "v")).toUrl("https://x.com/app?") should equal("https://x.com/app/a?k=v")
    Location(List("a")).toUrl("https://x.com/app/?") should equal("https://x.com/app/a")
  }

  test("toUrl(base) rejects a base with a fragment") {
    an[IllegalArgumentException] should be thrownBy Location(List("a")).toUrl("https://example.com/#top")
    an[IllegalArgumentException] should be thrownBy Location(List("a")).toUrl("https://example.com/?x=1#top")
  }

  test("parsePathAndQuery returns the normalized Location, resolving encoded dot segments too") {
    Location.parsePathAndQuery("/a/../%2E%2e/b/./c") should equal(Location(List("b", "c")))
  }

  test("parseQuery separates parameters on & and not on ;") {
    Location.parseQuery("a=1;b=2&c=3") should equal(List("a" -> "1;b=2", "c" -> "3"))
  }

  test("parseQuery replaces unpaired surrogates with U+FFFD whether or not a value needs decoding, keeping pairs") {
    Location.parseQuery("a=\ud800&b=\udc00+&c=\ud83d\ude00%41") should
      equal(List("a" -> "\ufffd", "b" -> "\ufffd ", "c" -> "\ud83d\ude00A"))
  }

  test("the strict parsers accept an escaped U+FFFD, which is valid UTF-8") {
    Location.parsePathAndQueryStrict("/%EF%BF%BD") should equal(Some(Location(List("\ufffd"))))
    Location.parseQueryStrict("a=%EF%BF%BD") should equal(Some(List("a" -> "\ufffd")))
  }

  test("the strict parsers reject unpaired surrogates") {
    Location.parsePathAndQueryStrict("/\ud800") should equal(None)
    Location.parseQueryStrict("a=\udc00") should equal(None)
  }

  test("Path(\"\") does not compile") {
    assertCompiles("""Path("a")""")
    assertDoesNotCompile("""Path("")""")
  }

  test("\"\" :/: … does not compile") {
    assertCompiles("""import simplerouter.syntax.*; "x" :/: "a"""")
    assertDoesNotCompile("""import simplerouter.syntax.*; "" :/: "a"""")
  }

  test("\"\" :&: … does not compile") {
    assertCompiles("""import simplerouter.syntax.*; "x" :&: Param[Int]("a")""")
    assertDoesNotCompile("""import simplerouter.syntax.*; "" :&: Param[Int]("a")""")
  }

  test("Path, :/: and :&: reject an empty literal that isn't a compile-time constant") {
    val empty = ""
    an[IllegalArgumentException] should be thrownBy Path(empty)
    an[IllegalArgumentException] should be thrownBy {
      import simplerouter.syntax.*
      empty :/: "a"
    }
    an[IllegalArgumentException] should be thrownBy {
      import simplerouter.syntax.*
      empty :&: Param[Int]("a")
    }
  }
}
