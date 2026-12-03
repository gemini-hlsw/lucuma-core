// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.geom.gmos

import cats.syntax.all.*
import lucuma.core.enums.GmosNorthFpu
import lucuma.core.enums.GmosNorthIfuFpu
import lucuma.core.enums.GmosSouthFpu
import lucuma.core.enums.GmosSouthIfuFpu
import lucuma.core.enums.Site
import lucuma.core.geom.*
import lucuma.core.geom.syntax.all.*
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.math.syntax.int.*

/**
  * GMOS science area geometry.
  */
trait GmosScienceAreaGeometry {

  // base target
  def base: ShapeExpression =
    ShapeExpression.point(Offset.Zero)

  def pointAt(posAngle: Angle, offsetPos: Offset): ShapeExpression =
    base.shapeAt(offsetPos, posAngle)

  val imaging: ShapeExpression =
    imagingFov(330340.mas, 33840.mas)

  // TODO: This may not be the correct shape, verify
  val mos: ShapeExpression =
    imagingFov(314240.mas, 17750.mas)

  // GMMPS "slit placement area" for GMOS MOS masks
  // It is a a polygon whose vertices come from the GMMPS Hamamatsu FoV definitions,
  // in arcsec relative to the pointing center, in the pre-image's pixel axes.
  val mosVerticesNorth: List[(Int, Int)] =
    List(
      (-128, -164), (-163, -131), (-163, 131), (-130, 164),
      (130, 164),   (164, 129),   (164, 48),    (155, 48),
      (155, -65),   (164, -65),   (164, -106),  (114, -164)
    )

  val mosVerticesSouth: List[(Int, Int)] =
    List(
      (-130, -159), (-163, -125), (-163, 136), (-133, 166),
      (136, 166),   (165, 136),   (165, 50),   (150, 50),
      (150, -50),   (165, -50),   (165, -105), (115, -159)
    )

  private def mosOutlineFromVertices(vertices: List[(Int, Int)]): ShapeExpression =
    ShapeExpression.polygonAt(
      vertices.map((x, y) => ((-x).arcsec.p, y.arcsec.q))*
    )

  val mosOutlineNorth: ShapeExpression =
    mosOutlineFromVertices(mosVerticesNorth)

  val mosOutlineSouth: ShapeExpression =
    mosOutlineFromVertices(mosVerticesSouth)

  object mosModeNorth:
    def shapeAt(posAngle: Angle, offsetPos: Offset): ShapeExpression =
      mosOutlineNorth.shapeAt(offsetPos, posAngle)

  object mosModeSouth:
    def shapeAt(posAngle: Angle, offsetPos: Offset): ShapeExpression =
      mosOutlineSouth.shapeAt(offsetPos, posAngle)

  object imagingMode:
    def shapeAt(posAngle: Angle, offsetPos: Offset): ShapeExpression =
      imaging.shapeAt(offsetPos, posAngle)

  /**
   * The lenslet field the target falls in. The IFU also has a dedicated sky field, half as wide and
   * 60" away, but it is deliberately not part of this shape: the science area says where the target
   * may sit, and including a field an arcminute off would inflate every radius derived from it.
   */
  def ifuFov(fieldWidth: Angle): ShapeExpression =
    ShapeExpression.centeredRectangle(fieldWidth, IfuFieldHeight)

  /**
   * The sky lenslet field, half as wide as the target field because one pseudo-slit samples half of
   * each. It does not sit on the base: see [[ifuSkyOffset]].
   */
  def ifuSkyFov(fieldWidth: Angle, site: Site): ShapeExpression =
    ShapeExpression.centeredRectangle(ifuSkyFieldWidth(fieldWidth), IfuFieldHeight) ↗
      ifuSkyOffset(fieldWidth, site)

  inline def ifuSkyFieldWidth(fieldWidth: Angle): Angle =
    fieldWidth.bisect

  /**
   * Where the sky field lands once the target field is centred on the base. The two fields are a
   * fixed [[IfuFieldSeparation]] apart, so re-centring shifts the sky field by the difference of the
   * two half-widths on top of that.
   *
   * North puts it East of the base and South mirrors it West, the `OT-10` flip in OCS
   * `GmosScienceAreaGeometry.ifuFOV`. Beware the frame: OCS states those rectangles in the shape
   * frame, where `x = -p`, so the negative x it uses for North is a positive `p` here.
   */
  def ifuSkyOffset(fieldWidth: Angle, site: Site): Offset =
    val p = IfuFieldSeparation + fieldWidth.bisect - ifuSkyFieldWidth(fieldWidth).bisect
    (site match
      case Site.GN => p
      case Site.GS => -p
    ).offsetInP

  object ifuMode:
    def shapeAt(
      posAngle:   Angle,
      offsetPos:  Offset,
      fieldWidth: Angle
    ): ShapeExpression =
      ifuFov(fieldWidth).shapeAt(offsetPos, posAngle)

    /**
     * The sky field, drawn separately so it can be labelled: it is nowhere near the base. Empty
     * for the nod & shuffle units, which mask it.
     */
    def skyShapeAt(
      posAngle:  Angle,
      offsetPos: Offset,
      fpu:       Either[GmosNorthIfuFpu, GmosSouthIfuFpu]
    ): ShapeExpression =
      fpu
        .fold(
          north => ifuSkyFov(north.fieldWidth, Site.GN).some,
          south => Option.when(south.hasSkyField)(ifuSkyFov(south.fieldWidth, Site.GS))
        )
        .fold(ShapeExpression.empty)(_.shapeAt(offsetPos, posAngle))

  object longSlitMode:
    def shapeAt(
      posAngle:  Angle,
      offsetPos: Offset,
      fpu:       Either[GmosNorthFpu, GmosSouthFpu]
    ): ShapeExpression =
      shapeFromLongSlitFpu(fpu).shapeAt(offsetPos, posAngle)

  private def shapeFromLongSlitFpu(fpu: Either[GmosNorthFpu, GmosSouthFpu]): ShapeExpression =
    fpu.fold(
      {
        case n @ (GmosNorthFpu.Ns0 | GmosNorthFpu.Ns1 |
                  GmosNorthFpu.Ns2 | GmosNorthFpu.Ns3 |
                  GmosNorthFpu.Ns4 | GmosNorthFpu.Ns5) =>
          nsFov(n.effectiveSlitWidth)

        case GmosNorthFpu.Ifu2Slits | GmosNorthFpu.IfuBlue | GmosNorthFpu.IfuRed | GmosNorthFpu.Pinhole =>
          ShapeExpression.empty

        case n@(GmosNorthFpu.LongSlit_0_25 | GmosNorthFpu.LongSlit_0_50 |
                GmosNorthFpu.LongSlit_0_75 | GmosNorthFpu.LongSlit_1_00 |
                GmosNorthFpu.LongSlit_1_50 | GmosNorthFpu.LongSlit_2_00 |
                GmosNorthFpu.LongSlit_5_00) =>
          longSlitFov(n.effectiveSlitWidth)
      },
      {
        case n@(GmosSouthFpu.Ns1 | GmosSouthFpu.Ns2 |
                GmosSouthFpu.Ns3 | GmosSouthFpu.Ns4 |
                GmosSouthFpu.Ns5) =>
          nsFov(n.effectiveSlitWidth)

        case GmosSouthFpu.Ifu2Slits | GmosSouthFpu.IfuBlue |
             GmosSouthFpu.IfuRed | GmosSouthFpu.IfuNS2Slits | GmosSouthFpu.IfuNSBlue |
             GmosSouthFpu.IfuNSRed | GmosSouthFpu.Pinhole =>
          ShapeExpression.empty

        case s@(GmosSouthFpu.LongSlit_0_25 | GmosSouthFpu.LongSlit_0_50 |
                GmosSouthFpu.LongSlit_0_75 | GmosSouthFpu.LongSlit_1_00 |
                GmosSouthFpu.LongSlit_1_50 | GmosSouthFpu.LongSlit_2_00 |
                GmosSouthFpu.LongSlit_5_00) =>
          longSlitFov(s.effectiveSlitWidth)
      }
    )

  private def imagingFov(size: Angle, corner: Angle): ShapeExpression = {
    val centerCcdWidth: Angle = 165600.mas
    val gapWidth: Angle       = 3000.mas

    val z = Angle.Angle0

    // Used to make a square rotated by 45 degrees with side length =
    // sqrt(2 * ((size/2) + (size/2 - corner))^2) = sqrt(2*(size - corner)^2)
    // n = distance from center to any vertex of square
    val n = size - corner

    // `ccd` is a square with the corners cut such that each missing corner is a
    // right isosceles triangle with the equal sides of length `corner`.
    val ccd = ShapeExpression.centeredRectangle(size, size) ∩
      ShapeExpression.polygonAt((z.p, n.q), (n.p, z.q), (z.p, -n.q), (-n.p, z.q))

    // Detector gap at the origin.
    val gap = ShapeExpression.centeredRectangle(gapWidth, size)

    // Offset of detector gap from the center
    val off = (centerCcdWidth + gapWidth).bisect.offsetInP

    // There are two gaps so three disjoint CCDs.
    ccd - (gap ↗ off) - (gap ↗ -off)
  }

  def longSlitFov(width: Angle): ShapeExpression = {
    val h = LongSlitHeight
    val g = 3200.mas

    val x = width.bisect
    val d = h + g

    // Slit in three sections of length `h` separated by gaps `g`.
    (-1 to 1).foldLeft(ShapeExpression.empty) { (e, i) =>
      val y = h.bisect + Angle.fromMicroarcseconds(d.toMicroarcseconds * i)
      e ∪ ShapeExpression.rectangleAt((x.p, y.q), (-x.p, (y - h).q))
    }
  }

  private def nsFov(size: Angle): ShapeExpression =
    ShapeExpression.centeredRectangle(size, NodAndShuffleHeight)
}

object scienceArea extends GmosScienceAreaGeometry
