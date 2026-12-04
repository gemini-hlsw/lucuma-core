// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.enums

import cats.effect.IO
import cats.effect.std.Random
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.geom.OffsetGenerator
import lucuma.core.math.Offset
import lucuma.core.util.Enumerated
import munit.CatsEffectSuite

class ImagingOffsetPresetSuite extends CatsEffectSuite:

  private val presets: List[ImagingOffsetPreset] =
    Enumerated[GnirsImagingOffsetPreset].all ++ Enumerated[Flamingos2ImagingOffsetPreset].all

  private def arcsec(o: Offset): (BigDecimal, BigDecimal) =
    Offset.signedDecimalArcseconds.get(o)

  private def grid(g: OffsetGenerator.Uniform, count: Int): IO[List[(BigDecimal, BigDecimal)]] =
    Random.scalaUtilRandom[IO].flatMap: r =>
      given Random[IO] = r
      g.generate[IO](PosInt.unsafeFrom(count)).map(_.toList.map(arcsec))

  private def assertGrid(points: List[(BigDecimal, BigDecimal)], side: Int, clue: String): Unit =
    assertEquals(points.distinct.size, side * side, clue)
    assertEquals(points.map(_._1).distinct.size, side, clue)
    assertEquals(points.map(_._2).distinct.size, side, clue)

  test("every object region yields a 3x3 grid at 9 points"):
    presets.traverse_ : p =>
      grid(p.objectOffsets, 9).map(assertGrid(_, 3, p.tag))

  test("every sky region yields a 3x3 grid at the preset sky count"):
    presets.traverse_ : p =>
      p.skyOffsets.traverse_ : sky =>
        grid(sky, p.skyCount.value).map(assertGrid(_, 3, p.tag))

  test("the standard star region yields a 2x2 grid on its corners at 4 points"):
    grid(GnirsImagingOffsetPreset.StandardStar.objectOffsets, 4).map: points =>
      assertEquals(
        points.toSet,
        Set[(BigDecimal, BigDecimal)]((0, -3), (0, 3), (6, -3), (6, 3))
      )

  test("sky count is zero exactly when there is no sky pattern"):
    presets.foreach: p =>
      assertEquals(p.skyCount.value > 0, p.skyOffsets.isDefined, p.tag)

  test("GNIRS object and sky regions match the definitions"):
    import GnirsImagingOffsetPreset.*
    def corners(g: OffsetGenerator.Uniform) = (arcsec(g.cornerA), arcsec(g.cornerB))
    val circular = ((BigDecimal(0), BigDecimal(-3)), (BigDecimal(6), BigDecimal(3)))
    val keyhole  = ((BigDecimal(0), BigDecimal(-5)), (BigDecimal(10), BigDecimal(5)))
    val sky      = ((BigDecimal(240), BigDecimal(240)), (BigDecimal(300), BigDecimal(300)))
    assertEquals(corners(PointSourceCircular.objectOffsets), circular)
    assertEquals(corners(PointSourceKeyhole.objectOffsets), keyhole)
    assertEquals(corners(ExtendedSourceCircular.objectOffsets), circular)
    assertEquals(corners(ExtendedSourceKeyhole.objectOffsets), keyhole)
    assertEquals(corners(StandardStar.objectOffsets), circular)
    assertEquals(ExtendedSourceCircular.skyOffsets.map(corners), Some(sky))
    assertEquals(ExtendedSourceKeyhole.skyOffsets.map(corners), Some(sky))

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
