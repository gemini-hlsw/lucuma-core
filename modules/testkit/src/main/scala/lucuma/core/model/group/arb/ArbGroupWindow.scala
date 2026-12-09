// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.group
package arb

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

  given Arbitrary[GroupWindow] =
    Arbitrary:
      for
        p <- Gen.option(genInterval)
        a <- genInterval
      yield GroupWindow(p, a)

  given Cogen[GroupWindow] =
    Cogen[(Option[TimestampInterval], TimestampInterval)].contramap(w => (w.preferred, w.allowed))

object ArbGroupWindow extends ArbGroupWindow
