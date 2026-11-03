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

  property("oneOf") = {
    // Scalacheck's Arbitrary for Java enums doesn't link on Scala.js
    implicit val arbDayOfWeek: Arbitrary[DayOfWeek] = Arbitrary(Gen.oneOf(DayOfWeek.values().toSeq))
    testStringable(Stringable.oneOf(DayOfWeek.values())(_.name))
  }
  property("oneOf parses only the names") = Stringable.oneOf(List(1, 2))(_.toString).parse("3") ?= None
  property("oneOf rejects values with the same name") =
    Prop(scala.util.Try(Stringable.oneOf(List(1, 11))(_.toString.take(1))).isFailure)
}
