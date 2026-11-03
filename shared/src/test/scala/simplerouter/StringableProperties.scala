package simplerouter

import java.time.{DayOfWeek, Instant}

import org.scalacheck.Prop.*
import org.scalacheck.{Arbitrary, Gen, Prop, Properties}

object StringableProperties extends Properties("Stringable") {
  implicit def arbInstant: Arbitrary[Instant] = Arbitrary(Arbitrary.arbitrary[Long].map(Instant.ofEpochMilli))

  def testStringable[A: Arbitrary](s: Stringable[A]) = forAll { (a: A) =>
    s.parse(s.format(a)).fold(falsified :| s"couldn't parse '${s.format(a)}'")(p => p ?= a)
  }

  property("string") = testStringable(implicitly[Stringable[String]])
  property("long") = testStringable(implicitly[Stringable[Long]])
  property("int") = testStringable(implicitly[Stringable[Int]])
  property("bool") = testStringable(implicitly[Stringable[Boolean]])

  property("oneOf parses each value's name as that value") = {
    val dayOfWeek = Stringable.oneOf(DayOfWeek.values())(_.name)
    val days      = DayOfWeek.values().toList
    days.map(dayOfWeek.format).map(dayOfWeek.parse) ?= days.map(Some(_))
  }
  property("oneOf throws IllegalArgumentException when two values have the same name") =
    Prop.throws(classOf[IllegalArgumentException])(Stringable.oneOf(List(1, 11))(_.toString.take(1)))

  // As a List, because arrays aren't compared by content
  property("base64Url parses what it formats") = testStringable(Stringable.base64Url.xmap(_.toList)(_.toArray))
  property("base64Url formats with only unreserved URL characters") = forAll { (bytes: Array[Byte]) =>
    val s = Stringable.base64Url.format(bytes)
    s.forall(c => c.isLetterOrDigit && c < 128 || c == '-' || c == '_') :| s
  }
  property("base64Url gives None, not an exception, for text that isn't base64url") =
    Stringable.base64Url.parse("a+b/") ?= None

  // Strings made mostly of the characters that need escaping
  private val genEscapable     = Gen.listOf(Gen.stringOf(Gen.oneOf('a', ',', ':', '~')))
  private val separatedStrings = Stringable.separatedList[String]()

  property("separatedList") = {
    implicit val arbEscapable: Arbitrary[List[String]] = Arbitrary(genEscapable)
    testStringable(separatedStrings)
  }
  property("separatedList of Int") = testStringable(Stringable.separatedList[Int]())
  property("separatedList in separatedList") = {
    implicit val inner: Stringable[List[String]]          = Stringable.separatedList[String](':')
    implicit val arbNested: Arbitrary[List[List[String]]] = Arbitrary(Gen.listOf(genEscapable))
    testStringable(Stringable.separatedList[List[String]]())
  }
  property("separatedList escapes") = separatedStrings.format(List("a,b", "c~", "")) ?= "a~,b,c~~,"
  property("separatedList of nothing") =
    (separatedStrings.format(Nil) ?= "") && (separatedStrings.parse("") ?= Some(Nil))
  property("separatedList of one empty element") =
    (separatedStrings.format(List("")) ?= "~") && (separatedStrings.parse("~") ?= Some(List("")))
  property("separatedList doesn't parse an unknown escape") = separatedStrings.parse("a~b") ?= None
  property("separatedList doesn't parse an element that doesn't parse") =
    Stringable.separatedList[Int]().parse("1,x") ?= None
  property("separatedList rejects ~ as a separator") =
    Prop(scala.util.Try(Stringable.separatedList[String]('~')).isFailure)
}
