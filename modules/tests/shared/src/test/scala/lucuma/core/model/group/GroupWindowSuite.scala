// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.group

import cats.kernel.laws.discipline.*
import cats.syntax.order.*
import lucuma.core.model.group.arb.ArbGroupWindow
import munit.DisciplineSuite
import org.scalacheck.Prop.forAll

final class GroupWindowSuite extends DisciplineSuite:

  import ArbGroupWindow.given

  checkAll("Eq[GroupWindow]", EqTests[GroupWindow].eqv)

  property("the arbitrary keeps preferred within allowed"):
    forAll: (w: GroupWindow) =>
      w.preferred.forall(p => w.allowed.start <= p.start && p.end <= w.allowed.end)
