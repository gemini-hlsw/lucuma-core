// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.enums

import cats.syntax.all.*
import lucuma.core.geom.OffsetGenerator
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.util.Enumerated
import munit.FunSuite

class ImagingOffsetPresetSuite extends FunSuite:

  private type Point = (BigDecimal, BigDecimal)

  private val presets: List[ImagingOffsetPreset] =
    Enumerated[GnirsImagingOffsetPreset].all ++ Enumerated[Flamingos2ImagingOffsetPreset].all

  private def points(g: OffsetGenerator.FixedGrid): Set[Point] =
    g.positions.toList.map(Offset.signedDecimalArcseconds.get).toSet

  // The n x n grid spanning two opposite corners, as the presets are specified.
  private def spanning(n: Int, a: (Int, Int), b: (Int, Int)): Set[Point] =
    def axis(lo: Int, hi: Int): List[BigDecimal] =
      (0 until n).toList.map(i => BigDecimal(lo) + BigDecimal(hi - lo) * i / (n - 1))
    (axis(a._1, b._1), axis(a._2, b._2)).mapN((p, q) => (p, q)).toSet

  private val Sky = spanning(3, (240, 240), (300, 300))

  test("GNIRS presets match the definitions"):
    import GnirsImagingOffsetPreset.*
    val circular = spanning(3, (0, -3), (6, 3))
    val keyhole  = spanning(3, (0, -5), (10, 5))
    assertEquals(points(PointSourceCircular.objectOffsets), circular)
    assertEquals(points(PointSourceKeyhole.objectOffsets), keyhole)
    assertEquals(points(ExtendedSourceCircular.objectOffsets), circular)
    assertEquals(points(ExtendedSourceKeyhole.objectOffsets), keyhole)
    assertEquals(points(StandardStar.objectOffsets), spanning(2, (0, -3), (6, 3)))
    assertEquals(PointSourceCircular.skyOffsets, none)
    assertEquals(PointSourceKeyhole.skyOffsets, none)
    assertEquals(StandardStar.skyOffsets, none)
    assertEquals(ExtendedSourceCircular.skyOffsets.map(points), Sky.some)
    assertEquals(ExtendedSourceKeyhole.skyOffsets.map(points), Sky.some)

  test("Flamingos 2 presets match the definitions"):
    import Flamingos2ImagingOffsetPreset.*
    assertEquals(points(PointSource.objectOffsets), spanning(3, (-15, -15), (15, 15)))
    assertEquals(points(ExtendedSource.objectOffsets), spanning(3, (-10, -10), (10, 10)))
    assertEquals(PointSource.skyOffsets, none)
    assertEquals(ExtendedSource.skyOffsets.map(points), Sky.some)

  test("presets of an instrument can be told apart by their values"):
    def distinct(ps: List[ImagingOffsetPreset]): Unit =
      assertEquals(ps.map(p => (p.objectOffsets, p.skyOffsets)).distinct.length, ps.length)
    distinct(Enumerated[GnirsImagingOffsetPreset].all)
    distinct(Enumerated[Flamingos2ImagingOffsetPreset].all)

  test("matching finds the preset with equal values, or none for custom offsets"):
    import ImagingOffsetPreset.matching
    Enumerated[GnirsImagingOffsetPreset].all.foreach: p =>
      assertEquals(matching[GnirsImagingOffsetPreset](p.objectOffsets, p.skyOffsets), p.some)
    Enumerated[Flamingos2ImagingOffsetPreset].all.foreach: p =>
      assertEquals(matching[Flamingos2ImagingOffsetPreset](p.objectOffsets, p.skyOffsets), p.some)
    val edited = OffsetGenerator.FixedGrid.stepP.replace(Angle.fromDoubleArcseconds(4))(GnirsImagingOffsetPreset.StandardStar.objectOffsets)
    assertEquals(matching[GnirsImagingOffsetPreset](edited, none), none)
    assertEquals(matching[GnirsImagingOffsetPreset](GnirsImagingOffsetPreset.StandardStar.objectOffsets, ImagingOffsetPreset.Sky), none)
    assertEquals(matching[Flamingos2ImagingOffsetPreset](GnirsImagingOffsetPreset.StandardStar.objectOffsets, none), none)

  test("3x3 presets start at their center, the standard star at its largest p and q corner"):
    presets.foreach: p =>
      val first = Offset.signedDecimalArcseconds.get(p.objectOffsets.positions.head)
      val expected: Point =
        if p.objectOffsets.includeCenter then Offset.signedDecimalArcseconds.get(p.objectOffsets.center)
        else (6, 3)
      assertEquals(first, expected, p.tag)

  test("sky steps equal object steps when there is a sky pattern"):
    presets.foreach: p =>
      val expected = if p.skyOffsets.isDefined then p.objectOffsets.positions.length else 0
      assertEquals(p.skyCount.value, expected, p.tag)

  test("only Y, J and K have a circular field"):
    assertEquals(
      GnirsFilter.values.filter(_.fieldShape === GnirsFieldShape.Circular).toSet,
      Set(GnirsFilter.Y, GnirsFilter.J, GnirsFilter.K)
    )

  test("keyhole presets exceed the field of any circular filter"):
    import GnirsImagingOffsetPreset.*
    val mixed = List(GnirsFilter.Order4, GnirsFilter.J)
    assert(PointSourceKeyhole.exceedsFieldOf(mixed))
    assert(ExtendedSourceKeyhole.exceedsFieldOf(mixed))
    assert(!PointSourceKeyhole.exceedsFieldOf(List(GnirsFilter.Order4, GnirsFilter.H2)))
    assert(!PointSourceCircular.exceedsFieldOf(mixed))
    assert(!StandardStar.exceedsFieldOf(mixed))
    assert(!PointSourceKeyhole.exceedsFieldOf(Nil))
