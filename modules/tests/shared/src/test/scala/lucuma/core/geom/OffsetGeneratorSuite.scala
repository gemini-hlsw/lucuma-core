// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.geom

import cats.effect.IO
import cats.effect.std.Random
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.FixedGridShape
import lucuma.core.enums.RandomOffsetShape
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

  def fixedGrid(shape: FixedGridShape, step: Int, c: Offset): OffsetGenerator.FixedGrid =
    OffsetGenerator.FixedGrid(shape, step.arcsec, step.arcsec, c)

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
      fixedGrid(FixedGridShape.ThreeByThree, s, arcsec(p, q))
        .generate[IO](9.refined)
        .map: offsets =>
          assertEquals(offsets.toList, arcsec(p, q) :: ring3x3(p, q, s))

  test("fixed grid 2x2 GNIRS standard star"):
    fixedGrid(FixedGridShape.TwoByTwo, 6, arcsec(3, 0)).generate[IO](4.refined).map: offsets =>
      assertEquals(offsets.toList, List(arcsec(6, 3), arcsec(0, 3), arcsec(0, -3), arcsec(6, -3)))

  test("fixed grid 2x2 plus center"):
    fixedGrid(FixedGridShape.TwoByTwoCenter, 2, Offset.Zero).generate[IO](5.refined).map: offsets =>
      assertEquals(
        offsets.toList,
        List(Offset.Zero, arcsec(1, 1), arcsec(-1, 1), arcsec(-1, -1), arcsec(1, -1))
      )

  test("fixed grid ignores the sign of the steps"):
    val pos = fixedGrid(FixedGridShape.ThreeByThree, 15, Offset.Zero)
    val neg = OffsetGenerator.FixedGrid(FixedGridShape.ThreeByThree, -(15.arcsec), -(15.arcsec))
    assertEquals(neg.positions, pos.positions)

  test("fixed grid wraps when count exceeds the grid"):
    val g = fixedGrid(FixedGridShape.TwoByTwoCenter, 2, Offset.Zero)
    g.generate[IO](12.refined).map: offsets =>
      val ps = g.positions.toList
      assertEquals(offsets.toList, ps ++ ps ++ ps.take(2))

  test("fixed grid truncates when count is below the grid"):
    val g = fixedGrid(FixedGridShape.ThreeByThree, 1, Offset.Zero)
    g.generate[IO](4.refined).map: offsets =>
      assertEquals(offsets.toList, g.positions.toList.take(4))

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

  test("random is a square by default"):
    assertEquals(OffsetGenerator.Random(5.arcsec).shape, RandomOffsetShape.Square)

  def circle(size: Angle, center: Offset, count: Int, seed: Int): IO[List[Offset]] =
    for
      given Random[IO] <- Random.scalaUtilRandomSeedInt[IO](seed)
      offsets          <- OffsetGenerator
                            .Random(size, center, RandomOffsetShape.Circle)
                            .generate[IO](PosInt.unsafeFrom(count))
    yield offsets.toList

  test("random circle generates correct number of offsets"):
    circle(5.arcsec, Offset.Zero, 10, 42).map(os => assertEquals(os.length, 10))

  List(1, 2, 7, 100).foreach: count =>
    test(s"random circle keeps $count offsets inside the circle"):
      val center = offset(3_000_000L, -2_000_000L)
      circle(10.arcsec, center, count, 42).map: os =>
        // 1 µas of slack for rounding to whole microarcseconds
        val limit = Angle.signedMicroarcseconds.get(5.arcsec) + 1
        assert(os.forall(o => Angle.signedMicroarcseconds.get(o.distance(center)) <= limit))

  test("random circle starts near the center"):
    // spacing a√π with a = 5 / √100, jittered by up to 0.4 of it in p and in q
    val maxJitter = 0.4 * 0.5 * math.sqrt(math.Pi) * math.sqrt(2.0)
    circle(10.arcsec, Offset.Zero, 100, 42).map: os =>
      val d = Angle.signedDecimalArcseconds.get(os.head.distance(Offset.Zero)).toDouble
      assert(d <= maxJitter + 1e-6)

  test("random circle is reproducible from the seed"):
    for
      a <- circle(10.arcsec, Offset.Zero, 50, 7)
      b <- circle(10.arcsec, Offset.Zero, 50, 7)
      c <- circle(10.arcsec, Offset.Zero, 50, 8)
    yield
      assertEquals(a, b)
      assertNotEquals(a, c)
      assertEquals(a.distinct.length, 50)

  test("random circle offsets come in greedy mean-distance order"):
    circle(10.arcsec, Offset.Zero, 30, 42).map: os =>
      val points = os.toVector.map: o =>
        val (p, q) = Offset.signedMicroarcseconds.get(o)
        (p.toDouble, q.toDouble)
      assertEquals(OffsetGenerator.greedyMeanDistanceOrder(points), (0 until 30).toList)

  test("greedy mean-distance order fills the biggest gap, ties to the lowest index"):
    val line = Vector(0.0, 1.0, 2.0, 3.0, 4.0).map(x => (x, 0.0))
    assertEquals(OffsetGenerator.greedyMeanDistanceOrder(line), List(0, 3, 1, 2, 4))

  test("past the limit the order takes the farthest point, ties to the lowest index"):
    val n     = OffsetGenerator.GreedyOrderLimit + 1
    val order = OffsetGenerator.greedyMeanDistanceOrder(Vector.tabulate(n)(x => (x.toDouble, 0.0)))
    assertEquals(order.take(4), List(0, n - 1, (n - 1) / 2, (n - 1) / 4))
    assertEquals(order.sorted, (0 until n).toList)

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

  // Offset n of a spiral lies at radius α√n, so the radius gives n back.
  def spiralIndices(count: Int): IO[List[Int]] =
    val size = 30.arcsec
    for
      given Random[IO] <- Random.scalaUtilRandomSeedInt[IO](42)
      offsets          <- OffsetGenerator.Spiral(size).generate[IO](PosInt.unsafeFrom(count))
    yield
      val α = size.toSignedDoubleRadians / 2.0 / math.sqrt(count.toDouble)
      offsets.toList.map: o =>
        val r = o.distance(Offset.Zero).toSignedDoubleRadians / α
        (r * r).round.toInt

  test("spiral keeps every offset of the layout"):
    spiralIndices(50).map: indices =>
      assertEquals(indices.sorted, (0 until 50).toList)

  test("spiral keeps every offset past the greedy order limit"):
    val n = OffsetGenerator.GreedyOrderLimit + 1
    spiralIndices(n).map: indices =>
      assertEquals(indices.sorted, (0 until n).toList)

  test("spiral covers the circle from the first offsets"):
    spiralIndices(20).map: indices =>
      val reach = indices.take(5).map(n => math.sqrt(n / 20.0))
      assertEquals(indices.head, 0)
      // In radial order the first five stay within 45% of the radius.
      assert(reach.max > 0.7, s"first five reach only ${reach.max} of the radius")
      assert(reach.count(_ > 0.45) >= 3, s"first five stay near the center: $reach")

  // Order from the prototype, offsets-generator.py spiral --num 20 --order mean
  test("spiral takes the offsets in greedy mean-distance order"):
    assertIO(
      spiralIndices(20),
      List(0, 6, 10, 4, 8, 7, 9, 11, 5, 12, 13, 19, 18, 14, 17, 15, 16, 3, 2, 1)
    )

  test("spiral single point"):
    for
      given Random[IO] <- Random.scalaUtilRandomSeedInt[IO](42)
      offsets          <- OffsetGenerator.Spiral(5.arcsec).generate[IO](1.refined)
    yield
      assertEquals(offsets.length, 1)
      val distance = offsets.head.distance(Offset.Zero)
      assert(distance.toSignedDoubleRadians < 0.001)
