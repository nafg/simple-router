package simplerouter

import java.time.{DayOfWeek, Instant}

import org.scalacheck.Prop.*
import org.scalacheck.{Arbitrary, Prop, Properties}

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
}
