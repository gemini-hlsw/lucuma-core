// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.group

import cats.kernel.laws.discipline.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.scalacheck.numeric.*
import eu.timepit.refined.types.numeric.PosShort
import lucuma.core.model.group.arb.ArbGroupConstraints
import lucuma.core.model.group.arb.ArbGroupTiming
import monocle.law.discipline.LensTests
import monocle.law.discipline.PrismTests
import munit.DisciplineSuite
import org.scalacheck.Cogen
import org.scalacheck.Prop.forAll

final class GroupConstraintsSuite extends DisciplineSuite:

  import ArbGroupConstraints.given
  import ArbGroupTiming.given

  given Cogen[PosShort] = Cogen[Short].contramap(_.value)

  checkAll("Eq[GroupConstraints]", EqTests[GroupConstraints].eqv)
  checkAll("GroupConstraints.and", PrismTests(GroupConstraints.and))
  checkAll("GroupConstraints.or", PrismTests(GroupConstraints.or))
  checkAll("GroupConstraints.And.ordered", LensTests(GroupConstraints.And.ordered))
  checkAll("GroupConstraints.And.timing", LensTests(GroupConstraints.And.timing))
  checkAll("GroupConstraints.Or.minimumRequired", LensTests(GroupConstraints.Or.minimumRequired))

  property("fold picks the case's function"):
    forAll: (c: GroupConstraints) =>
      c.fold(a => GroupConstraints.and.getOption(c) == Some(a), o => GroupConstraints.or.getOption(c) == Some(o))
