// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.syntax

import lucuma.core.model.Group
import lucuma.core.model.Observation
import lucuma.core.syntax.ids.*

class IdsSuite extends munit.FunSuite:

  test("literals build ids"):
    assertEquals(1L.obsId, Observation.Id.fromLong(1L).get)
    assertEquals(0x2aL.groupId, Group.Id.fromLong(42L).get)

  test("non-positive literals don't compile"):
    assert(compileErrors("0L.obsId").contains("Ids must be positive."))
    assert(compileErrors("-1L.groupId").contains("Ids must be positive."))
