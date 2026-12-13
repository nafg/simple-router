package simplerouter.derivation

import org.scalacheck.Prop.*
import org.scalacheck.{Arbitrary, Gen, Properties}
import simplerouter.Stringable
import simplerouter.laws.StringableLaws.roundTrip

object StringablePartProperties extends Properties("StringablePart") {
  case class Range(from: String, to: Option[String])
  case class NestedOption(value: Option[Option[String]])
  case class Node(value: String, next: Option[Node])

  sealed trait Filter
  object Filter {
    case class Label(text: Option[String]) extends Filter
  }

  case class Flag(value: Option[Boolean])
  object Flag {
    implicit val optionBoolean: Stringable[Option[Boolean]] =
      Stringable[Option[Boolean]] {
        case "yes" => Some(Some(true))
        case "no"  => Some(Some(false))
        case "-"   => Some(None)
        case _     => None
      }(_.fold("-")(if (_) "yes" else "no"))
  }

  implicit val rangeStringable: Stringable[Range]               = StringableDerivation.derived[Range]
  implicit val nestedOptionStringable: Stringable[NestedOption] = StringableDerivation.derived[NestedOption]
  implicit val nodeStringable: Stringable[Node]                 = StringableDerivation.derived[Node]
  implicit val filterStringable: Stringable[Filter]             = StringableDerivation.derived[Filter]
  implicit val flagStringable: Stringable[Flag]                 = {
    import Flag.optionBoolean
    StringableDerivation.derived[Flag]
  }

  /** Weighted toward the characters the format treats specially */
  private val text = Gen.listOf(Gen.frequency(1 -> Gen.oneOf(',', '~'), 2 -> Gen.alphaNumChar)).map(_.mkString)

  implicit val arbRange: Arbitrary[Range]               =
    Arbitrary(Gen.zip(text, Gen.option(text)).map { case (a, b) => Range(a, b) })
  implicit val arbNestedOption: Arbitrary[NestedOption] = Arbitrary(Gen.option(Gen.option(text)).map(NestedOption(_)))
  implicit val arbNode: Arbitrary[Node]                 = Arbitrary(Gen.nonEmptyListOf(text).map { values =>
    values.init.foldRight(Node(values.last, None))((value, next) => Node(value, Some(next)))
  })
  implicit val arbFilter: Arbitrary[Filter]             = Arbitrary(Gen.option(text).map(Filter.Label(_)))

  property("an Option field round-trips") = roundTrip(rangeStringable)
  property("an Option of an Option round-trips") = roundTrip(nestedOptionStringable)
  property("a case class recursive through an Option round-trips") = roundTrip(nodeStringable)
  property("an Option field of a sealed trait's subtype round-trips") = roundTrip(filterStringable)

  property("None is the empty text") = rangeStringable.format(Range("0900", None)) ?= "0900,"
  property("Some is the text of its value") = rangeStringable.format(Range("0900", Some("1700"))) ?= "0900,1700"
  property("Some of an empty text or one starting with ~ has a ~ before it") =
    (rangeStringable.format(Range("0900", Some(""))) ?= "0900,~") &&
      (rangeStringable.format(Range("0900", Some("~a"))) ?= "0900,~~a")

  property("a Stringable for an Option field's type takes priority") = flagStringable.format(Flag(None)) ?= "-"
}
