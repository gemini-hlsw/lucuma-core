// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.geom.gmos

import cats.syntax.all.*
import lucuma.core.enums.GmosNorthIfuFpu
import lucuma.core.enums.GmosSouthIfuFpu
import lucuma.core.geom.ScienceAreaGeometrySuite
import lucuma.core.geom.ShapeExpression
import lucuma.core.geom.jts.interpreter.given
import lucuma.core.math.Angle
import lucuma.core.math.Offset

class GmosScienceAreaGeometrySuite extends ScienceAreaGeometrySuite:

  private def ifuSides(fieldWidth: Angle): (Angle, Angle) =
    sides(scienceArea.ifuMode.shapeAt(Angle.Angle0, Offset.Zero, fieldWidth))

  // GmosCommonType.IFU_FOV: the target lenslet field is 7" x 5"; masking to one
  // pseudo-slit halves it across p, leaving 3.5" x 5".
  test("two-slit IFU science area is the full target field (7\" x 5\")"):
    List(GmosNorthIfuFpu.TwoSlits.fieldWidth, GmosSouthIfuFpu.TwoSlits.fieldWidth).foreach: w =>
      val (p, q) = ifuSides(w)
      assertCloseArcsec(p, 7.0)
      assertCloseArcsec(q, 5.0)

  test("either one-slit IFU science area is half the target field (3.5\" x 5\")"):
    List(GmosNorthIfuFpu.OneSlitRed.fieldWidth,  GmosNorthIfuFpu.OneSlitBlue.fieldWidth,
         GmosSouthIfuFpu.OneSlitRed.fieldWidth,  GmosSouthIfuFpu.OneSlitBlue.fieldWidth).foreach: w =>
      val (p, q) = ifuSides(w)
      assertCloseArcsec(p, 3.5)
      assertCloseArcsec(q, 5.0)

  private type IfuFpu = Either[GmosNorthIfuFpu, GmosSouthIfuFpu]

  private def skyShape(fpu: IfuFpu): ShapeExpression =
    scienceArea.ifuMode.skyShapeAt(Angle.Angle0, Offset.Zero, fpu)

  private def skySides(fpu: IfuFpu): (Angle, Angle) =
    sides(skyShape(fpu))

  private def skyCentreArcsecP(fpu: IfuFpu): Double =
    val b = skyShape(fpu).eval.boundingOffsets
    (b.topLeft.p.toAngle.toSignedDoubleDegrees + b.bottomRight.p.toAngle.toSignedDoubleDegrees) / 2.0 * 3600.0

  // The sky bundle is half the width of the target bundle: one pseudo-slit samples half of each.
  test("sky field is half the width of the target field"):
    val (p2, q2) = skySides(GmosNorthIfuFpu.TwoSlits.asLeft)
    assertCloseArcsec(p2, 3.5)
    assertCloseArcsec(q2, 5.0)
    val (p1, q1) = skySides(GmosNorthIfuFpu.OneSlitRed.asLeft)
    assertCloseArcsec(p1, 1.75)
    assertCloseArcsec(q1, 5.0)

  // OCS GmosScienceAreaGeometry.ifuFOV, OT-10: South mirrors the sky bundle about the base.
  // OCS states those rectangles in the shape frame, where x = -p, so its negative x for North is
  // East, a positive p here. Getting this backwards, as we did, points an observer's sky bundle at
  // the wrong patch of sky.
  test("sky field sits ~62\" away, East in North and West in South"):
    assertEqualsDouble(skyCentreArcsecP(GmosNorthIfuFpu.TwoSlits.asLeft), 61.75, 0.01)
    assertEqualsDouble(skyCentreArcsecP(GmosSouthIfuFpu.TwoSlits.asRight), -61.75, 0.01)

  test("one-slit sky field shifts in with the narrower fields"):
    assertEqualsDouble(skyCentreArcsecP(GmosNorthIfuFpu.OneSlitRed.asLeft), 60.875, 0.01)
    assertEqualsDouble(skyCentreArcsecP(GmosSouthIfuFpu.OneSlitRed.asRight), -60.875, 0.01)

  // OCS GmosScienceAreaGeometry.ifuFOV narrows the target field by 2" for nod & shuffle and
  // draws no sky field.
  test("nod & shuffle IFU science area is 2\" narrower (5\" x 5\", 2.5\" x 5\" for one slit)"):
    val (p2, q2) = ifuSides(GmosSouthIfuFpu.NsTwoSlits.fieldWidth)
    assertCloseArcsec(p2, 5.0)
    assertCloseArcsec(q2, 5.0)
    List(GmosSouthIfuFpu.NsOneSlitRed, GmosSouthIfuFpu.NsOneSlitBlue).foreach: u =>
      val (p1, q1) = ifuSides(u.fieldWidth)
      assertCloseArcsec(p1, 2.5)
      assertCloseArcsec(q1, 5.0)

  test("nod & shuffle IFU units have no sky field"):
    List(GmosSouthIfuFpu.NsTwoSlits, GmosSouthIfuFpu.NsOneSlitRed, GmosSouthIfuFpu.NsOneSlitBlue).foreach: u =>
      assert(skyShape(u.asRight).eval.area.toMicroarcsecondsSquared === 0L, u.toString)
