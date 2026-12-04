// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.geom

import cats.effect.IO
import cats.effect.std.Random
import lucuma.core.enums.FixedGridShape
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.math.syntax.int.*
import lucuma.core.refined.auto.*
import munit.CatsEffectSuite

class OffsetGeneratorSuite extends CatsEffectSuite:

  def offset(pµas: Long, qµas: Long): Offset =
    Offset.signedMicroarcseconds.reverseGet((pµas, qµas))

  def row(qµas: Long)(pµas: Long*): List[Offset] =
    pµas.toList.map(p => offset(p, qµas))

  test("uniform is correct when the region is empty"):
    OffsetGenerator.Uniform(Offset.Zero, Offset.Zero).generate[IO](5.refined).map: offsets =>
      assertEquals(offsets.toList, List(Offset.Zero, Offset.Zero, Offset.Zero, Offset.Zero, Offset.Zero))

  test("uniform is correct when the region has no width"):
    OffsetGenerator.Uniform(Offset.Zero, offset(0L, 10_000_000L)).generate[IO](5.refined).map: offsets =>
      assertEquals(
        offsets.toList,
        List(
          offset(0L, 10_000_000L),
          offset(0L,  7_500_000L),
          offset(0L,  5_000_000L),
          offset(0L,  2_500_000L),
          offset(0L,          0L)
        )
      )

  test("uniform is correct when the region has no height"):
    OffsetGenerator.Uniform(Offset.Zero, offset(10_000_000L, 0L)).generate[IO](5.refined).map: offsets =>
      assertEquals(
        offsets.toList,
        List(
          offset(10_000_000L, 0L),
          offset( 7_500_000L, 0L),
          offset( 5_000_000L, 0L),
          offset( 2_500_000L, 0L),
          offset(         0L, 0L)
        )
      )

  test("uniform selects the upper left corner"): // recall p increases to the left
    OffsetGenerator.Uniform(offset(10_000_000L, 5_000_000L), offset(20_000_000L, 0L)).generate[IO](1.refined).map: offsets =>
      assertEquals(offsets.toList, List(offset(20_000_000L, 5_000_000L)))

  test("uniform respects the aspect ratio (1:1)"):
    OffsetGenerator.Uniform(offset(10_000_000L, 10_000_000L), offset(20_000_000L, 20_000_000L)).generate[IO](4.refined).map: offsets =>
      assertEquals(
        offsets.toList,
        row(20_000_000)(20_000_000, 10_000_000) ++
        row(10_000_000)(20_000_000, 10_000_000)
      )

  test("uniform respects the aspect ratio (2:1) (8)"):
    OffsetGenerator.Uniform(offset(10_000_000L, 10_000_000L), offset(30_000_000L, 20_000_000L)).generate[IO](8.refined).map: offsets =>
      assertEquals(
        offsets.toList,
        row(20_000_000)(30_000_000, 23_333_334, 16_666_667, 10_000_000) ++
        row(10_000_000)(30_000_000, 23_333_334, 16_666_667, 10_000_000)
      )
    
  test("uniform respects the aspect ratio (2:1) (18)"):
    OffsetGenerator.Uniform(offset(10_000_000L, 10_000_000L), offset(30_000_000L, 20_000_000L)).generate[IO](18.refined).map: offsets =>
      assertEquals(
        offsets.toList,
        row(20_000_000)(30_000_000, 26_000_000, 22_000_000, 18_000_000, 14_000_000, 10_000_000) ++
        row(15_000_000)(30_000_000, 26_000_000, 22_000_000, 18_000_000, 14_000_000, 10_000_000) ++
        row(10_000_000)(30_000_000, 26_000_000, 22_000_000, 18_000_000, 14_000_000, 10_000_000)
      )

  test("uniform respects the aspect ratio (almost 2:1)"):
    OffsetGenerator.Uniform(offset(10_000_000L, 10_000_000L), offset(30_000_002L, 20_000_000L)).generate[IO](8.refined).map: offsets =>
      assertEquals(
        offsets.toList,
        row(20_000_000)(30_000_002, 23_333_335, 16_666_668, 10_000_000) ++
        row(10_000_000)(30_000_002, 23_333_335, 16_666_668, 10_000_000)
      )

  def arcsec(p: Int, q: Int): Offset =
    offset(p * 1_000_000L, q * 1_000_000L)

  def fixedGrid(
    shape:         FixedGridShape,
    step:          Int,
    c:             Offset,
    includeCenter: Boolean = false
  ): OffsetGenerator.FixedGrid =
    OffsetGenerator.FixedGrid(shape, step.arcsec, step.arcsec, c, includeCenter)

  def ring3x3(p: Int, q: Int, s: Int): List[Offset] =
    List(
      arcsec(p + s, q + s), arcsec(p, q + s), arcsec(p - s, q + s), arcsec(p - s, q),
      arcsec(p - s, q - s), arcsec(p, q - s), arcsec(p + s, q - s), arcsec(p + s, q)
    )

  List(
    ("GNIRS circular object", 3, 0, 3),
    ("GNIRS keyhole object", 5, 0, 5),
    ("sky", 270, 270, 30),
    ("Flamingos 2 point source", 0, 0, 15),
    ("Flamingos 2 extended source", 0, 0, 10)
  ).foreach: (name, p, q, s) =>
    test(s"fixed grid 3x3 plus center $name"):
      fixedGrid(FixedGridShape.ThreeByThree, s, arcsec(p, q), includeCenter = true)
        .generate[IO](9.refined)
        .map: offsets =>
          assertEquals(offsets.toList, arcsec(p, q) :: ring3x3(p, q, s))

  test("fixed grid 3x3 without center is the ring"):
    fixedGrid(FixedGridShape.ThreeByThree, 15, Offset.Zero).generate[IO](8.refined).map: offsets =>
      assertEquals(offsets.toList, ring3x3(0, 0, 15))

  test("fixed grid 2x2 GNIRS standard star"):
    fixedGrid(FixedGridShape.TwoByTwo, 6, arcsec(3, 0)).generate[IO](4.refined).map: offsets =>
      assertEquals(offsets.toList, List(arcsec(6, 3), arcsec(0, 3), arcsec(0, -3), arcsec(6, -3)))

  test("fixed grid 2x2 plus center"):
    fixedGrid(FixedGridShape.TwoByTwo, 2, Offset.Zero, includeCenter = true).generate[IO](5.refined).map: offsets =>
      assertEquals(
        offsets.toList,
        List(Offset.Zero, arcsec(1, 1), arcsec(-1, 1), arcsec(-1, -1), arcsec(1, -1))
      )

  test("fixed grid wraps when count exceeds the grid"):
    val g = fixedGrid(FixedGridShape.TwoByTwo, 2, Offset.Zero, includeCenter = true)
    g.generate[IO](12.refined).map: offsets =>
      val ps = g.positions.toList
      assertEquals(offsets.toList, ps ++ ps ++ ps.take(2))

  test("fixed grid truncates when count is below the grid"):
    val g = fixedGrid(FixedGridShape.ThreeByThree, 1, Offset.Zero)
    g.generate[IO](4.refined).map: offsets =>
      assertEquals(offsets.toList, g.positions.toList.take(4))

  // test("grid generates correct number of offsets"):
  //   OffsetGenerator.Grid(4.refined, 1.arcsec, 2.arcsec).generate[IO](3.refined).map: offsets =>
  //     assertEquals(offsets.length, 12) // 3 * 4

  // test("grid generates symmetric pattern around center"):
  //   OffsetGenerator.Grid(3.refined, 1.arcsec, 1.arcsec).generate[IO](3.refined).map: offsets =>
  //     assertEquals(offsets.length, 9)
  //     assert(offsets.toList.contains(Offset.Zero))
  //     val centerIndex = offsets.toList.indexOf(Offset.Zero)
  //     assert(centerIndex >= 0)

  // test("grid handles single point"):
  //   OffsetGenerator.Grid(1.refined, 1.arcsec, 1.arcsec).generate[IO](1.refined).map: offsets =>
  //     assertEquals(offsets.length, 1)
  //     assertEquals(offsets.head, Offset.Zero)

  // Test random generation
  test("random generates correct number of offsets"):
    for
      given Random[IO] <- Random.scalaUtilRandomSeedInt[IO](42)
      offsets          <- OffsetGenerator.Random(5.arcsec).generate[IO](10.refined)
    yield assertEquals(offsets.length, 10)

  test("random generates offsets within expected bounds"):
    val size = 10.arcsec
    for
      given Random[IO] <- Random.scalaUtilRandomSeedInt[IO](42)
      offsets          <- OffsetGenerator.Random(size).generate[IO](20.refined)
    yield
      // All offsets should be within the diameter
      val maxDistance = offsets.toList.map(_.distance(Offset.Zero)).maxBy(_.toSignedDoubleRadians)
      assert(maxDistance.toSignedDoubleRadians <= size.toSignedDoubleRadians * 0.8)

  // Test spiral generation
  test("spiral generates correct number of offsets"):
    assertIO(
      for
        given Random[IO] <- Random.scalaUtilRandomSeedInt[IO](42)
        offsets          <- OffsetGenerator.Spiral(8.arcsec).generate[IO](15.refined)
      yield offsets.length,
      15
    )

  test("spiral first point is at center"):
    for
      given Random[IO] <- Random.scalaUtilRandomSeedInt[IO](42)
      offsets          <- OffsetGenerator.Spiral(5.arcsec).generate[IO](10.refined)
    yield
      val firstDistance = offsets.head.distance(Offset.Zero)
      assert(firstDistance.toSignedDoubleRadians < 0.001)

  test("spiral single point"):
    for
      given Random[IO] <- Random.scalaUtilRandomSeedInt[IO](42)
      offsets          <- OffsetGenerator.Spiral(5.arcsec).generate[IO](1.refined)
    yield
      assertEquals(offsets.length, 1)
      val distance = offsets.head.distance(Offset.Zero)
      assert(distance.toSignedDoubleRadians < 0.001)

  // test("negative step sizes work"):
  //   val offsets = OffsetGenerator.Grid(2.refined, -1.arcsec, -1.arcsec).generate[IO](2.refined)
  //   assertEquals(offsets.length, 4)

  // test("gridP generates P components"):
  //   val components = OffsetGenerator.gridP(5.refined, 1.arcsec)
  //   assertEquals(components.length, 5)
  //   // P components should be symmetric around center
  //   val pValues = components.toList.map(_.toAngle.toSignedDoubleRadians).sorted
  //   assertEquals(pValues.length, 5)

  // test("gridQ generates Q components"):
  //   val components = OffsetGenerator.gridQ(3.refined, 2.arcsec)
  //   assertEquals(components.length, 3)
  //   // Should have center
  //   assert(components.toList.contains(Offset.Q.Zero))

  // test("randomP generates P components"):
  //   for
  //     given Random[IO] <- Random.scalaUtilRandomSeedInt[IO](42)
  //     components       <- OffsetGenerator.randomP[IO](10.refined, 5.arcsec)
  //   yield assertEquals(components.length, 10)

  // test("randomQ generates Q components"):
  //   for
  //     given Random[IO] <- Random.scalaUtilRandomSeedInt[IO](42)
  //     components       <- OffsetGenerator.randomQ[IO](8.refined, 4.arcsec)
  //   yield assertEquals(components.length, 8)
