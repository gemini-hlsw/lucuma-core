// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.enums

import cats.data.NonEmptyList
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.geom.OffsetGenerator
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.model.sequence.imaging.Expansion
import lucuma.core.model.sequence.imaging.Pattern
import lucuma.core.model.sequence.imaging.PatternGenerator
import lucuma.core.model.sequence.imaging.Segment
import lucuma.core.util.Enumerated
import munit.FunSuite

class ImagingOffsetPresetSuite extends FunSuite:

  private type Point = (BigDecimal, BigDecimal)

  private val presets: List[ImagingOffsetPreset] =
    Enumerated[GnirsImagingOffsetPreset].all ++ Enumerated[Flamingos2ImagingOffsetPreset].all

  private def grids(p: ImagingOffsetPreset): List[OffsetGenerator.FixedGrid] =
    p.pattern.generators.toList.collect:
      case PatternGenerator.Computed(g: OffsetGenerator.FixedGrid, _, _) => g

  private def points(g: OffsetGenerator.FixedGrid): Set[Point] =
    g.positions.toList.map(Offset.signedDecimalArcseconds.get).toSet

  private def obj(p: ImagingOffsetPreset): Set[Point] = points(grids(p).head)

  private def sky(p: ImagingOffsetPreset): Option[Set[Point]] = grids(p).lift(1).map(points)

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
    assertEquals(obj(PointSourceCircular), circular)
    assertEquals(obj(PointSourceKeyhole), keyhole)
    assertEquals(obj(ExtendedSourceCircular), circular)
    assertEquals(obj(ExtendedSourceKeyhole), keyhole)
    assertEquals(obj(StandardStar), spanning(2, (0, -3), (6, 3)))
    assertEquals(sky(PointSourceCircular), none)
    assertEquals(sky(PointSourceKeyhole), none)
    assertEquals(sky(StandardStar), none)
    assertEquals(sky(ExtendedSourceCircular), Sky.some)
    assertEquals(sky(ExtendedSourceKeyhole), Sky.some)

  test("Flamingos 2 presets match the definitions"):
    import Flamingos2ImagingOffsetPreset.*
    assertEquals(obj(PointSource), spanning(3, (-15, -15), (15, 15)))
    assertEquals(obj(ExtendedSource), spanning(3, (-10, -10), (10, 10)))
    assertEquals(sky(PointSource), none)
    assertEquals(sky(ExtendedSource), Sky.some)

  test("presets of an instrument can be told apart by their values"):
    def distinct(ps: List[ImagingOffsetPreset]): Unit =
      assertEquals(ps.map(_.pattern).distinctBy(p => (p.generators, p.segments)).length, ps.length)
    distinct(Enumerated[GnirsImagingOffsetPreset].all)
    distinct(Enumerated[Flamingos2ImagingOffsetPreset].all)

  test("matching finds the preset with equal values, or none for a custom pattern"):
    import ImagingOffsetPreset.matching
    import GnirsImagingOffsetPreset.StandardStar
    Enumerated[GnirsImagingOffsetPreset].all.foreach: p =>
      assertEquals(matching[GnirsImagingOffsetPreset](p.pattern), p.some)
    Enumerated[Flamingos2ImagingOffsetPreset].all.foreach: p =>
      assertEquals(matching[Flamingos2ImagingOffsetPreset](p.pattern), p.some)

    def rebuilt(
      p:   ImagingOffsetPreset,
      gen: PatternGenerator => PatternGenerator = identity,
      seg: Segment => Segment = identity
    ): Pattern =
      Pattern.from(p.pattern.generators.toList.map(gen), p.pattern.segments.toList.map(seg)).fold(sys.error, identity)

    val reseeded = rebuilt(
      StandardStar,
      { case c: PatternGenerator.Computed => c.copy(seed = 7L); case g => g },
      s => s.copy(guiding = s.guideState.some)
    )
    assertEquals(matching[GnirsImagingOffsetPreset](reseeded), StandardStar.some)

    val edited = rebuilt(
      StandardStar,
      {
        case PatternGenerator.Computed(g: OffsetGenerator.FixedGrid, s, n) =>
          PatternGenerator.Computed(OffsetGenerator.FixedGrid.stepP.replace(Angle.fromDoubleArcseconds(4))(g), s, n)
        case g                                                             => g
      }
    )
    assertEquals(matching[GnirsImagingOffsetPreset](edited), none)
    assertEquals(matching[GnirsImagingOffsetPreset](rebuilt(StandardStar, seg = _.copy(count = PosInt.unsafeFrom(2).some))), none)
    assertEquals(matching[Flamingos2ImagingOffsetPreset](StandardStar.pattern), none)

  test("3x3 presets start at their center, the standard star at its largest p and q corner"):
    presets.foreach: p =>
      val g     = grids(p).head
      val first = Offset.signedDecimalArcseconds.get(g.positions.head)
      val expected: Point =
        if g.rows.value === 3 then Offset.signedDecimalArcseconds.get(g.center)
        else (6, 3)
      assertEquals(first, expected, p.tag)

  test("each cycle takes the whole object grid, then the whole sky grid"):
    presets.foreach: p =>
      val gs       = grids(p)
      val expected = gs.zipWithIndex.map: (g, i) =>
        Segment(i, if i === 0 then OffsetPurpose.Object else OffsetPurpose.Sky, none, PosInt.unsafeFrom(g.positions.length).some)
      assertEquals(p.pattern.segments.toList, expected, p.tag)
      assertEquals(gs.length, p.pattern.generators.length, p.tag)

  test("an extended source repeats object then sky until the filter has its exposures"):
    val stops = Expansion.expand(
      Expansion.Input(
        Flamingos2ImagingOffsetPreset.ExtendedSource.pattern,
        Expansion.FilterOrder.Grouped,
        NonEmptyList.one(("J", PosInt.unsafeFrom(12))),
        PosInt.unsafeFrom(1),
        roundUp = true
      )
    )
    val cycle = List.fill(9)(OffsetPurpose.Object) ++ List.fill(9)(OffsetPurpose.Sky)
    assertEquals(stops.map(_.telescopeConfig.purpose), cycle ++ cycle)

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
