// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.group
package arb

import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp
import lucuma.core.util.TimestampInterval
import lucuma.core.util.arb.ArbTimestamp
import lucuma.core.util.arb.ArbTimestampInterval
import org.scalacheck.Arbitrary
import org.scalacheck.Arbitrary.*
import org.scalacheck.Cogen
import org.scalacheck.Gen

trait ArbGroupWindow:
  import ArbTimestamp.given
  import ArbTimestampInterval.given

  // Intervals with no end of their own as well as bounded ones.
  private val genInterval: Gen[TimestampInterval] =
    Gen.oneOf(arbitrary[Timestamp].map(TimestampInterval.from), arbitrary[TimestampInterval])

  // A timestamp within `i`, its ends included.
  private def genWithin(i: TimestampInterval): Gen[Timestamp] =
    Gen.choose(0L, i.timeSpan.toMicroseconds).map(d => i.start +| TimeSpan.unsafeFromMicroseconds(d))

  // An interval within `allowed`, as `preferred` always is.  It has no end of
  // its own only if `allowed` has none either.
  private def genPreferred(allowed: TimestampInterval): Gen[TimestampInterval] =
    for
      s <- genWithin(allowed)
      e <- if allowed.end == Timestamp.Max then Gen.oneOf(Gen.const(Timestamp.Max), genWithin(allowed))
           else genWithin(allowed)
    yield TimestampInterval.between(s, e)

  given Arbitrary[GroupWindow] =
    Arbitrary:
      for
        a <- genInterval
        p <- Gen.option(genPreferred(a))
      yield GroupWindow(p, a)

  given Cogen[GroupWindow] =
    Cogen[(Option[TimestampInterval], TimestampInterval)].contramap(w => (w.preferred, w.allowed))

object ArbGroupWindow extends ArbGroupWindow
