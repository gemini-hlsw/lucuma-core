// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.enums

import cats.syntax.all.*
import lucuma.core.util.Enumerated
import munit.FunSuite

/** `fromFpu` is the inverse of the widening each IFU aperture carries. */
class GmosIfuFpuSuite extends FunSuite:

  test("north: fromFpu round-trips every aperture"):
    Enumerated[GmosNorthIfuFpu].all.foreach: u =>
      assertEquals(GmosNorthIfuFpu.fromFpu(u.fpu), u.some)

  test("south: fromFpu round-trips every aperture"):
    Enumerated[GmosSouthIfuFpu].all.foreach: u =>
      assertEquals(GmosSouthIfuFpu.fromFpu(u.fpu), u.some)

  test("north: everything else is empty"):
    val ifu = Enumerated[GmosNorthIfuFpu].all.map(_.fpu).toSet
    Enumerated[GmosNorthFpu].all.filterNot(ifu).foreach: f =>
      assertEquals(GmosNorthIfuFpu.fromFpu(f), none, s"unexpected match for $f")

  test("south: everything else is empty"):
    val ifu = Enumerated[GmosSouthIfuFpu].all.map(_.fpu).toSet
    Enumerated[GmosSouthFpu].all.filterNot(ifu).foreach: f =>
      assertEquals(GmosSouthIfuFpu.fromFpu(f), none, s"unexpected match for $f")

  test("south: the nod & shuffle apertures are the nod & shuffle IFU units"):
    assertEquals(
      Enumerated[GmosSouthIfuFpu].all.filter(_.isNodAndShuffle).map(_.fpu),
      List(GmosSouthFpu.IfuNS2Slits, GmosSouthFpu.IfuNSRed, GmosSouthFpu.IfuNSBlue)
    )

  // OCS `GmosScienceAreaGeometry.ifuFOV` narrows the 7" field by 2" and drops the sky field.
  test("south: nod & shuffle masks 2 arcsec of the field and all of the sky field"):
    assertEquals(GmosSouthIfuFpu.NsTwoSlits.fieldWidth.toMicroarcseconds, GmosSouthIfuFpu.TwoSlits.fieldWidth.toMicroarcseconds - 2_000_000L)
    assertEquals(GmosSouthIfuFpu.NsOneSlitRed.fieldWidth, GmosSouthIfuFpu.NsTwoSlits.fieldWidth.bisect)
    assertEquals(GmosSouthIfuFpu.NsOneSlitBlue.fieldWidth, GmosSouthIfuFpu.NsOneSlitRed.fieldWidth)
    Enumerated[GmosSouthIfuFpu].all.foreach: u =>
      assertEquals(u.hasSkyField, !u.isNodAndShuffle, u.toString)
