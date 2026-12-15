// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.group

import cats.kernel.laws.discipline.*
import lucuma.core.model.group.arb.ArbGroupStanding
import munit.DisciplineSuite
import org.scalacheck.Prop.forAll

final class GroupStandingSuite extends DisciplineSuite:

  import ArbGroupStanding.given

  checkAll("Eq[GroupStanding]", EqTests[GroupStanding].eqv)

  property("the deciding group is the one named, if any"):
    forAll: (s: GroupStanding) =>
      s match
        case GroupStanding.Viable           => assertEquals(s.decidingGroup, None)
        case GroupStanding.Complete(g)      => assertEquals(s.decidingGroup, Some(g))
        case GroupStanding.Unschedulable(g) => assertEquals(s.decidingGroup, Some(g))
