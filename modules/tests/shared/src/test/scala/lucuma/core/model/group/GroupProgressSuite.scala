// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.group

import cats.data.NonEmptyList
import cats.kernel.laws.discipline.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.GroupStatus
import lucuma.core.model.Observation
import lucuma.core.model.group.arb.ArbGroupProgress
import lucuma.core.syntax.display.*
import lucuma.core.syntax.ids.*
import munit.DisciplineSuite

final class GroupProgressSuite extends DisciplineSuite:

  import ArbGroupProgress.given

  checkAll("Eq[GroupProgress]", EqTests[GroupProgress].eqv)

  private val ObsId: Observation.Id = 1L.obsId
  private val Order: GroupConstraintViolation.Waivable =
    GroupConstraintViolation.Waivable.Order(Right(ObsId))

  test("only an unschedulable group's violations block it"):
    val unschedulable =
      GroupProgress.Unschedulable(NonNegInt.MinValue, PosInt.MinValue, NonEmptyList.one(Order))
    val ongoing       =
      GroupProgress.Ongoing(NonNegInt.MinValue, PosInt.MinValue, None, permitted = List(Order))
    assertEquals(unschedulable.blockingViolations, List(Order))
    assertEquals(ongoing.blockingViolations, Nil)

  test("the status labels"):
    assertEquals(
      GroupStatus.values.toList.map(_.shortName),
      List("Empty", "Not started", "In progress", "Complete", "Can't complete")
    )
