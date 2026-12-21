// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.group

import cats.kernel.laws.discipline.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.scalacheck.numeric.*
import eu.timepit.refined.types.numeric.PosShort
import lucuma.core.enums.GroupNightsType
import lucuma.core.enums.GroupTimingType
import lucuma.core.model.group.arb.ArbGroupNights
import lucuma.core.model.group.arb.ArbGroupTiming
import lucuma.core.util.arb.ArbTimeSpan
import monocle.law.discipline.LensTests
import monocle.law.discipline.PrismTests
import munit.DisciplineSuite
import org.scalacheck.Cogen
import org.scalacheck.Prop.forAll

final class GroupTimingSuite extends DisciplineSuite:

  import ArbGroupNights.given
  import ArbGroupTiming.given
  import ArbTimeSpan.given

  given Cogen[PosShort] = Cogen[Short].contramap(_.value)

  checkAll("Eq[GroupTiming]", EqTests[GroupTiming].eqv)
  checkAll("GroupTiming.noTiming", PrismTests(GroupTiming.noTiming))
  checkAll("GroupTiming.cadence", PrismTests(GroupTiming.cadence))
  checkAll("GroupTiming.consecutive", PrismTests(GroupTiming.consecutive))
  checkAll("GroupTiming.NoTiming.nights", LensTests(GroupTiming.NoTiming.nights))
  checkAll("GroupTiming.Cadence.strict", LensTests(GroupTiming.Cadence.strict))
  checkAll("GroupTiming.Cadence.minimumInterval", LensTests(GroupTiming.Cadence.minimumInterval))
  checkAll("GroupTiming.Cadence.maximumInterval", LensTests(GroupTiming.Cadence.maximumInterval))
  checkAll("GroupTiming.Cadence.nights", LensTests(GroupTiming.Cadence.nights))
  checkAll("GroupTiming.Consecutive.strict", LensTests(GroupTiming.Consecutive.strict))

  checkAll("Eq[GroupNights]", EqTests[GroupNights].eqv)
  checkAll("GroupNights.perNight", PrismTests(GroupNights.perNight))
  checkAll("GroupNights.PerNight.minimum", LensTests(GroupNights.PerNight.minimum))
  checkAll("GroupNights.PerNight.maximum", LensTests(GroupNights.PerNight.maximum))

  property("the timing type names the case"):
    forAll: (t: GroupTiming) =>
      val expected = t match
        case GroupTiming.NoTiming(_)         => GroupTimingType.NoTiming
        case GroupTiming.Cadence(_, _, _, _) => GroupTimingType.Cadence
        case GroupTiming.Consecutive(_)      => GroupTimingType.Consecutive
      assertEquals(t.timingType, expected)

  property("the nights type names the case"):
    forAll: (n: GroupNights) =>
      val expected = n match
        case GroupNights.AnyNight       => GroupNightsType.AnyNight
        case GroupNights.SameNight      => GroupNightsType.SameNight
        case GroupNights.PerNight(_, _) => GroupNightsType.PerNight
      assertEquals(n.nightsType, expected)
