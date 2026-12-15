package simplerouter

import org.scalacheck.Properties
import simplerouter.laws.StringableLaws.roundTrip

object StringableProperties extends Properties("Stringable") {
  property("bool parses what it formats") = roundTrip(Stringable.bool)
}
