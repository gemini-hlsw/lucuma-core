// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.group
package arb

import eu.timepit.refined.scalacheck.numeric.*
import eu.timepit.refined.types.numeric.PosShort
import lucuma.core.enums.GroupNightsType
import lucuma.core.util.arb.ArbEnumerated
import org.scalacheck.Arbitrary
import org.scalacheck.Arbitrary.*
import org.scalacheck.Cogen
import org.scalacheck.Gen

trait ArbGroupNights:
  import ArbEnumerated.given

  given Arbitrary[GroupNights.PerNight] =
    Arbitrary:
      for
        mn <- arbitrary[PosShort]
        mx <- arbitrary[Option[PosShort]]
      yield GroupNights.PerNight(mn, mx)

  given Arbitrary[GroupNights] =
    Arbitrary:
      Gen.oneOf(
        Gen.const(GroupNights.AnyNight),
        Gen.const(GroupNights.SameNight),
        arbitrary[GroupNights.PerNight]
      )

  given Cogen[GroupNights.PerNight] =
    Cogen[(Short, Option[Short])].contramap(p => (p.minimum.value, p.maximum.map(_.value)))

  given Cogen[GroupNights] =
    Cogen[(GroupNightsType, Option[GroupNights.PerNight])].contramap: n =>
      (n.nightsType, GroupNights.perNight.getOption(n))

object ArbGroupNights extends ArbGroupNights
