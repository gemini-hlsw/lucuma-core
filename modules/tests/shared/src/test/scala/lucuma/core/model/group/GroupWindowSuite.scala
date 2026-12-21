// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.group

import cats.kernel.laws.discipline.*
import cats.syntax.order.*
import lucuma.core.model.group.arb.ArbGroupWindow
import lucuma.core.util.Timestamp
import lucuma.core.util.arb.ArbTimestamp
import munit.DisciplineSuite
import org.scalacheck.Prop.forAll

final class GroupWindowSuite extends DisciplineSuite:

  import ArbGroupWindow.given
  import ArbTimestamp.given

  checkAll("Eq[GroupWindow]", EqTests[GroupWindow].eqv)
  checkAll("Eq[GroupWindowInterval]", EqTests[GroupWindowInterval].eqv)

  property("the arbitrary keeps preferred within allowed"):
    forAll: (w: GroupWindow) =>
      w.preferred.forall: p =>
        w.allowed.startAfter <= p.startAfter &&
        w.allowed.startBy.forall(b => p.startBy.exists(_ <= b))

  property("an interval exists exactly when its bounds are in order"):
    forAll: (a: Timestamp, b: Option[Timestamp]) =>
      val actual = GroupWindowInterval.from(a, b)
      assertEquals(actual.isDefined, b.forall(a <= _))
      actual.foreach: i =>
        assertEquals((i.startAfter, i.startBy), (a, b))

  property("an interval may be empty"):
    forAll: (t: Timestamp) =>
      assert(GroupWindowInterval.from(t, Some(t)).isDefined)
