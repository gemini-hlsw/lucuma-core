// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.group
package arb

import cats.Order.catsKernelOrderingForOrder
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp
import lucuma.core.util.arb.ArbTimestamp
import org.scalacheck.Arbitrary
import org.scalacheck.Arbitrary.*
import org.scalacheck.Cogen
import org.scalacheck.Gen

trait ArbGroupWindow:
  import ArbTimestamp.given

  given Arbitrary[GroupWindowInterval] =
    Arbitrary:
      for
        ts <- Gen.listOfN(2, arbitrary[Timestamp]).map(_.sorted)
        b  <- Gen.option(Gen.const(ts(1)))
      yield GroupWindowInterval.unsafeFrom(ts(0), b)

  // A timestamp from `t0` to `t1`, both included.
  private def genBetween(t0: Timestamp, t1: Timestamp): Gen[Timestamp] =
    Gen.choose(0L, TimeSpan.between(t0, t1).toMicroseconds).map(d => t0 +| TimeSpan.unsafeFromMicroseconds(d))

  // An interval within `allowed`, as `preferred` always is: it starts no
  // earlier, and if `allowed` has a latest start, it has one no later.
  private def genPreferred(allowed: GroupWindowInterval): Gen[GroupWindowInterval] =
    val latest = allowed.startBy.getOrElse(Timestamp.Max)
    for
      a <- genBetween(allowed.startAfter, latest)
      b <- genBetween(a, latest).flatMap(t => if allowed.startBy.isDefined then Gen.some(t) else Gen.option(t))
    yield GroupWindowInterval.unsafeFrom(a, b)

  given Arbitrary[GroupWindow] =
    Arbitrary:
      for
        a <- arbitrary[GroupWindowInterval]
        p <- Gen.option(genPreferred(a))
      yield GroupWindow(p, a)

  given Cogen[GroupWindowInterval] =
    Cogen[(Timestamp, Option[Timestamp])].contramap(i => (i.startAfter, i.startBy))

  given Cogen[GroupWindow] =
    Cogen[(Option[GroupWindowInterval], GroupWindowInterval)].contramap(w => (w.preferred, w.allowed))

object ArbGroupWindow extends ArbGroupWindow
