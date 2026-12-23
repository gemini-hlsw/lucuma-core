// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.sequence.gmos

import cats.kernel.laws.discipline.*
import cats.syntax.all.*
import lucuma.core.enums.GmosNorthIfuFpu
import lucuma.core.enums.GmosSouthIfuFpu
import lucuma.core.enums.Site
import lucuma.core.model.sequence.gmos.arb.ArbGmosIfuFpu
import lucuma.core.util.Enumerated
import lucuma.core.util.arb.ArbEnumerated
import monocle.law.discipline.*
import munit.*

final class GmosIfuFpuSuite extends DisciplineSuite:
  import ArbEnumerated.given
  import ArbGmosIfuFpu.given

  checkAll("Eq[GmosIfuFpu]",   EqTests[GmosIfuFpu].eqv)
  checkAll("GmosIfuFpu.north", PrismTests(GmosIfuFpu.north))
  checkAll("GmosIfuFpu.south", PrismTests(GmosIfuFpu.south))

  test("north units"):
    Enumerated[GmosNorthIfuFpu].all.foreach: u =>
      val fpu = GmosIfuFpu.North(u)
      assertEquals(fpu.site, Site.GN)
      assertEquals(fpu.fpu, u.fpu.asLeft)
      assertEquals(fpu.fieldWidth, u.fieldWidth)
      assert(fpu.hasSkyField, u.toString)

  test("south units"):
    Enumerated[GmosSouthIfuFpu].all.foreach: u =>
      val fpu = GmosIfuFpu.South(u)
      assertEquals(fpu.site, Site.GS)
      assertEquals(fpu.fpu, u.fpu.asRight)
      assertEquals(fpu.fieldWidth, u.fieldWidth)
      assertEquals(fpu.hasSkyField, u.hasSkyField, u.toString)
