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
        ts <- Gen.listOfN(3, arbitrary[Timestamp]).map(_.sorted)
        l  <- Gen.option(Gen.const(ts(1)))
        e  <- Gen.option(Gen.const(ts(2)))
      yield GroupWindowInterval.unsafeFrom(ts(0), l, e)

  // A timestamp from `t0` to `t1`, both included.
  private def genBetween(t0: Timestamp, t1: Timestamp): Gen[Timestamp] =
    Gen.choose(0L, TimeSpan.between(t0, t1).toMicroseconds).map(d => t0 +| TimeSpan.unsafeFromMicroseconds(d))

  // An interval within `allowed`, as `preferred` always is: it starts no
  // earlier, and has each limit that `allowed` has, no later.
  private def genPreferred(allowed: GroupWindowInterval): Gen[GroupWindowInterval] =
    val lastStart = (allowed.latestStart.toList ++ allowed.end.toList).minOption.getOrElse(Timestamp.Max)
    for
      s <- genBetween(allowed.start, lastStart)
      l <- genBetween(s, lastStart).flatMap(t => if allowed.latestStart.isDefined then Gen.some(t) else Gen.option(t))
      m  = l.getOrElse(s)
      e <- genBetween(m, allowed.end.getOrElse(Timestamp.Max)).flatMap(t => if allowed.end.isDefined then Gen.some(t) else Gen.option(t))
    yield GroupWindowInterval.unsafeFrom(s, l, e)

  given Arbitrary[GroupWindow] =
    Arbitrary:
      for
        a <- arbitrary[GroupWindowInterval]
        p <- Gen.option(genPreferred(a))
      yield GroupWindow(p, a)

  given Cogen[GroupWindowInterval] =
    Cogen[(Timestamp, Option[Timestamp], Option[Timestamp])].contramap(i => (i.start, i.latestStart, i.end))

  given Cogen[GroupWindow] =
    Cogen[(Option[GroupWindowInterval], GroupWindowInterval)].contramap(w => (w.preferred, w.allowed))

object ArbGroupWindow extends ArbGroupWindow
