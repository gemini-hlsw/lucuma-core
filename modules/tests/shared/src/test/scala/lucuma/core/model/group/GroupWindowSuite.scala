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

  // Whether `limit` is no later than `other`, where None is no limit.
  private def noLater(limit: Option[Timestamp], other: Option[Timestamp]): Boolean =
    other.forall(o => limit.exists(_ <= o))

  property("the arbitrary keeps preferred within allowed"):
    forAll: (w: GroupWindow) =>
      w.preferred.forall: p =>
        w.allowed.start <= p.start               &&
        noLater(p.latestStart, w.allowed.latestStart) &&
        noLater(p.end, w.allowed.end)

  property("an interval exists exactly when its bounds are in order"):
    forAll: (s: Timestamp, l: Option[Timestamp], e: Option[Timestamp]) =>
      val bounds  = s :: l.toList ::: e.toList
      val inOrder = bounds.zip(bounds.drop(1)).forall(_ <= _)
      val actual  = GroupWindowInterval.from(s, l, e)
      assertEquals(actual.isDefined, inOrder)
      actual.foreach: i =>
        assertEquals((i.start, i.latestStart, i.end), (s, l, e))

  property("an interval may be empty"):
    forAll: (t: Timestamp) =>
      assert(GroupWindowInterval.from(t, Some(t), Some(t)).isDefined)
