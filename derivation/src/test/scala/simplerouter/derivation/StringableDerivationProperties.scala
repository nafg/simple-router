package simplerouter.derivation

import org.scalacheck.Prop.*
import org.scalacheck.{Arbitrary, Gen, Prop, Properties}
import simplerouter.Stringable
import simplerouter.laws.StringableLaws.roundTrip

object StringableDerivationProperties extends Properties("StringableDerivation") {
  case class Wrapper(value: String)
  case class Pair(first: String, second: String)

  sealed trait Target
  object Target {
    case object ByRequest          extends Target
    case class ToGroup(id: Long)   extends Target
    case class Label(text: String) extends Target
  }

  sealed trait SameNames
  object First  { case object Name extends SameNames }
  object Second { case object Name extends SameNames }

  sealed trait Chain
  object Chain {
    case object End              extends Chain
    case class Link(next: Chain) extends Chain
  }

  implicit val wrapperStringable: Stringable[Wrapper] = StringableDerivation.derived[Wrapper]
  implicit val pairStringable: Stringable[Pair]       = StringableDerivation.derived[Pair]
  implicit val targetStringable: Stringable[Target]   = StringableDerivation.derived[Target]
  implicit val chainStringable: Stringable[Chain]     = StringableDerivation.derived[Chain]

  /** Weighted toward the characters the format treats specially */
  private val text = Gen.listOf(Gen.frequency(1 -> Gen.oneOf(',', '~'), 2 -> Gen.alphaNumChar)).map(_.mkString)

  implicit val arbPair: Arbitrary[Pair]     = Arbitrary(Gen.zip(text, text).map { case (a, b) => Pair(a, b) })
  implicit val arbTarget: Arbitrary[Target] =
    Arbitrary(
      Gen.oneOf(
        Gen.const(Target.ByRequest),
        Arbitrary.arbitrary[Long].map(Target.ToGroup(_)),
        text.map(Target.Label(_))
      )
    )

  property("a case class whose fields contain , and ~ round-trips") = roundTrip(pairStringable)
  property("a sealed trait round-trips") = roundTrip(targetStringable)

  property("a case class with one field is that field, unescaped") =
    (wrapperStringable.format(Wrapper("a,~b")) ?= "a,~b") && (wrapperStringable.parse("a,~b") ?= Some(Wrapper("a,~b")))
  property("all fields but the last are escaped") = pairStringable.format(Pair("a,~", "b,~")) ?= "a~,~~,b,~"
  property("a case object is its name") = targetStringable.format(Target.ByRequest) ?= "ByRequest"
  property("a subtype with fields is its name, a comma and its text") =
    targetStringable.format(Target.ToGroup(42)) ?= "ToGroup,42"

  property("subtypes with the same name are rejected") =
    Prop.throws(classOf[IllegalArgumentException])(StringableDerivation.derived[SameNames])

  property("a recursive sealed trait round-trips") = {
    val chain = Chain.Link(Chain.Link(Chain.End))
    chainStringable.parse(chainStringable.format(chain)) ?= Some(chain)
  }
}
