// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.group
package arb

import lucuma.core.util.TimeSpan
import lucuma.core.util.arb.ArbTimeSpan
import org.scalacheck.Arbitrary
import org.scalacheck.Arbitrary.*
import org.scalacheck.Cogen
import org.scalacheck.Gen

trait ArbGroupTiming:
  import ArbGroupNights.given
  import ArbTimeSpan.given

  given Arbitrary[GroupTiming.NoTiming] =
    Arbitrary(arbitrary[GroupNights].map(GroupTiming.NoTiming(_)))

  given Arbitrary[GroupTiming.Cadence] =
    Arbitrary:
      for
        s  <- arbitrary[Boolean]
        mi <- arbitrary[TimeSpan]
        ma <- arbitrary[Option[TimeSpan]]
        n  <- arbitrary[GroupNights]
      yield GroupTiming.Cadence(s, mi, ma, n)

  given Arbitrary[GroupTiming.Consecutive] =
    Arbitrary(arbitrary[Boolean].map(GroupTiming.Consecutive(_)))

  given Arbitrary[GroupTiming] =
    Arbitrary:
      Gen.oneOf(
        arbitrary[GroupTiming.NoTiming],
        arbitrary[GroupTiming.Cadence],
        arbitrary[GroupTiming.Consecutive]
      )

  given Cogen[GroupTiming.NoTiming] =
    Cogen[GroupNights].contramap(_.nights)

  given Cogen[GroupTiming.Cadence] =
    Cogen[(Boolean, TimeSpan, Option[TimeSpan], GroupNights)].contramap: c =>
      (c.strict, c.minimumInterval, c.maximumInterval, c.nights)

  given Cogen[GroupTiming.Consecutive] =
    Cogen[Boolean].contramap(_.strict)

  given Cogen[GroupTiming] =
    Cogen[Either[GroupTiming.NoTiming, Either[GroupTiming.Cadence, GroupTiming.Consecutive]]].contramap:
      _.fold(Left(_), c => Right(Left(c)), c => Right(Right(c)))

object ArbGroupTiming extends ArbGroupTiming
