// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.sequence.imaging

import cats.data.NonEmptyList
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.FixedGridShape
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.OffsetPurpose.Object
import lucuma.core.enums.OffsetPurpose.Sky
import lucuma.core.enums.StepGuideState
import lucuma.core.geom.OffsetGenerator
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.model.sequence.TelescopeConfig
import munit.FunSuite

class ExpansionSuite extends FunSuite:

  import Expansion.*
  import PatternGenerator.*

  private def p(n: Int): PosInt = PosInt.unsafeFrom(n)

  private def arcsec(n: Int): Angle = Angle.fromMicroarcseconds(n * 1_000_000L)

  private def at(pArcsec: Int): Offset =
    Offset(Offset.P(arcsec(pArcsec)), Offset.Q.Zero)

  private def grid(shape: FixedGridShape, center: Offset = Offset.Zero): PatternGenerator =
    Computed(OffsetGenerator.FixedGrid(shape, arcsec(20), arcsec(20), center), 0L, none)

  private def random(center: Offset = Offset.Zero, seed: Long = 1L, fixed: Option[Int] = none): PatternGenerator =
    Computed(OffsetGenerator.Random(arcsec(30), center), seed, fixed.map(p))

  private def spiral(center: Offset = Offset.Zero, seed: Long = 1L, fixed: Option[Int] = none): PatternGenerator =
    Computed(OffsetGenerator.Spiral(arcsec(30), center), seed, fixed.map(p))

  private def uniform(fixed: Option[Int] = none): PatternGenerator =
    Computed(OffsetGenerator.Uniform(at(-15), Offset(Offset.P(arcsec(15)), Offset.Q(arcsec(30)))), 0L, fixed.map(p))

  private def seg(g: Int, purpose: OffsetPurpose, n: Int): Segment =
    Segment(g, purpose, none, p(n).some)

  private def all(g: Int): Segment =
    Segment(g, Object, none, none)

  private def pattern(gs: PatternGenerator*)(ss: Segment*): Pattern =
    Pattern.from(gs.toList, ss.toList).fold(e => fail(e), identity)

  private def run(
    pat:     Pattern,
    filters: List[(String, Int)],
    order:   FilterOrder = FilterOrder.Grouped,
    e:       Int         = 1,
    roundUp: Boolean     = true
  ): List[Stop[String]] =
    expand(Input(pat, order, NonEmptyList.fromListUnsafe(filters.map((f, n) => (f, p(n)))), p(e), roundUp))

  private def counts(stops: List[Stop[String]]): (Int, Int) =
    (
      stops.filter(_.telescopeConfig.purpose === Object).foldMap(_.exposures),
      stops.filter(_.telescopeConfig.purpose === Sky).foldMap(_.exposures)
    )

  private def atoms(stops: List[Stop[String]]): Int =
    stops.map(_.atom).distinct.size

  private val objectThenSky: Pattern =
    pattern(grid(FixedGridShape.TwoByTwoCenter), grid(FixedGridShape.TwoByTwoCenter, at(300)))(
      seg(0, Object, 5), seg(1, Sky, 5)
    )

  private val skyBracket: Pattern =
    pattern(spiral(), spiral(at(300)), spiral(at(300)))(
      seg(1, Sky, 2), all(0), seg(2, Sky, 2)
    )

  test("sky bracket, single pass"):
    val stops = run(skyBracket, List("r" -> 12))
    assertEquals(counts(stops), (12, 4))
    assertEquals(atoms(stops), 1)
    // the copied sky generator repeats the positions taken before
    assertEquals(stops.take(2).map(_.telescopeConfig), stops.takeRight(2).map(_.telescopeConfig))
    assertEquals(stops.slice(2, 14).map(_.telescopeConfig.offset).distinct.size, 12)

  test("object then sky"):
    val stops = run(objectThenSky, List("J" -> 12))
    assertEquals(counts(stops), (15, 15))
    assertEquals(atoms(stops), 3)
    // a fixed grid gives the same positions in every cycle
    assertEquals(stops.take(10).map(_.telescopeConfig), stops.slice(10, 20).map(_.telescopeConfig))

  test("alternating object and sky"):
    val stops = run(pattern(objectThenSky.generators.toList*)(seg(0, Object, 1), seg(1, Sky, 1)), List("J" -> 12))
    assertEquals(counts(stops), (12, 12))
    assertEquals(atoms(stops), 12)
    // each cycle moves on to the next grid position
    assertEquals(stops.filter(_.telescopeConfig.purpose === Object).take(5).map(_.telescopeConfig.offset).distinct.size, 5)

  test("repeating sky bracket shares one sky generator"):
    val stops = run(pattern(random(), random(at(300)))(seg(1, Sky, 3), seg(0, Object, 6), seg(1, Sky, 3)), List("J" -> 12))
    assertEquals(counts(stops), (12, 12))
    assertEquals(stops.map(_.telescopeConfig.offset).distinct.size, 24)

  test("on-source grid"):
    val stops = run(pattern(grid(FixedGridShape.ThreeByThree))(seg(0, Object, 9)), List("J" -> 20))
    assertEquals(counts(stops), (27, 0))
    assert(stops.forall(_.atom.isEmpty))

  test("random offsets with a sky bracket"):
    val stops = run(
      pattern(random(), grid(FixedGridShape.TwoByTwoCenter, at(300)))(seg(1, Sky, 3), all(0), seg(1, Sky, 3)),
      List("J" -> 30)
    )
    assertEquals(counts(stops), (30, 6))
    // one sky generator, so the sky after carries on from the sky before
    assertEquals((stops.take(3) ++ stops.takeRight(3)).map(_.telescopeConfig.offset).distinct.size, 5)

  test("sky every 10"):
    val stops = run(
      pattern(random(), grid(FixedGridShape.TwoByTwoCenter, at(300)))(seg(0, Object, 10), seg(1, Sky, 5)),
      List("J" -> 30)
    )
    assertEquals(counts(stops), (30, 15))

  test("new random object and sky each cycle"):
    val stops = run(pattern(random(), random(at(300)))(seg(0, Object, 9), seg(1, Sky, 9)), List("J" -> 30))
    assertEquals(counts(stops), (36, 36))
    assertEquals(stops.map(_.telescopeConfig.offset).distinct.size, 72)

  test("random with a fixed count wraps"):
    val stops = run(pattern(random(fixed = 3.some))(seg(0, Object, 3)), List("J" -> 9))
    assertEquals(stops.map(_.telescopeConfig.offset).distinct.size, 3)
    assertEquals(stops.take(3), stops.slice(3, 6).map(_.copy(atom = stops.head.atom)))

  List("spiral" -> spiral(fixed = 3.some), "uniform" -> uniform(fixed = 3.some)).foreach: (name, gen) =>
    test(s"$name with a fixed count wraps"):
      val stops = run(pattern(gen)(seg(0, Object, 3)), List("J" -> 9))
      assertEquals(stops.map(_.telescopeConfig.offset).distinct.size, 3)
      assertEquals(stops.take(3), stops.slice(3, 6).map(_.copy(atom = stops.head.atom)))

  test("spiral and uniform without a fixed count do not repeat"):
    List(spiral(), uniform()).foreach: gen =>
      val stops = run(pattern(gen)(seg(0, Object, 3)), List("J" -> 9))
      assertEquals(stops.map(_.telescopeConfig.offset).distinct.size, 9)

  test("two filters, grouped"):
    val stops = run(objectThenSky, List("J" -> 12, "K" -> 7))
    assertEquals(counts(stops), (25, 25))
    assertEquals(stops.map(_.filter).distinct, List("J", "K"))
    assertEquals(stops.count(_.filter === "J"), 30)
    // every filter starts over at the first position
    assertEquals(
      stops.filter(_.filter === "K").map(_.telescopeConfig),
      stops.filter(_.filter === "J").take(20).map(_.telescopeConfig)
    )

  test("two filters, interleaved"):
    val grouped     = run(objectThenSky, List("J" -> 12, "K" -> 7))
    val interleaved = run(objectThenSky, List("J" -> 12, "K" -> 7), FilterOrder.Interleaved)
    assertEquals(counts(interleaved), (25, 25))
    assertEquals(
      interleaved.map(s => (s.filter, s.atom)).distinct.map(_._1),
      List("J", "K", "J", "K", "J")
    )
    // each filter keeps the positions it has when grouped
    List("J", "K").foreach: f =>
      assertEquals(
        interleaved.filter(_.filter === f).map(_.telescopeConfig),
        grouped.filter(_.filter === f).map(_.telescopeConfig)
      )

  test("four filters, interleaved, single pass"):
    val stops = run(pattern(random())(all(0)), List("g", "r", "i", "z").tupleRight(3), FilterOrder.Interleaved)
    assertEquals(counts(stops), (12, 0))
    assertEquals(stops.map(_.filter), List("g", "r", "i", "z", "g", "r", "i", "z", "g", "r", "i", "z"))
    // every filter visits the same three positions
    assertEquals(stops.map(_.telescopeConfig.offset).distinct.size, 3)
    assertEquals(stops.grouped(4).map(_.map(_.telescopeConfig.offset).distinct.size).toList, List(1, 1, 1))
    assert(stops.forall(_.atom.isEmpty))

  test("interleaved single pass, sky brackets every group"):
    val stops = run(skyBracket, List("g" -> 2, "r" -> 4), FilterOrder.Interleaved)
    val sky   = stops.filter(_.telescopeConfig.purpose === Sky)
    assertEquals(atoms(stops), 2)
    assertEquals(counts(stops), (6, 16))
    assertEquals(
      stops.takeWhile(_.atom === 0.some).map(s => (s.filter, s.telescopeConfig.purpose)),
      List("g", "g", "r", "r").tupleRight(Sky) ++ List("g", "r", "r").tupleRight(Object) ++ List("r", "r", "g", "g").tupleRight(Sky)
    )
    // the sky after mirrors the sky before, and every group reuses it
    assertEquals(sky.slice(4, 8).map(_.telescopeConfig), sky.take(4).reverse.map(_.telescopeConfig))
    assertEquals(sky.drop(8).map(_.telescopeConfig), sky.take(8).map(_.telescopeConfig))

  test("interleaved single pass, the sky after is mirrored across its segments"):
    val pat   = pattern(spiral(), spiral(at(300)), spiral(at(600)))(all(0), seg(1, Sky, 1), seg(2, Sky, 1))
    val sky   = run(pat, List("g" -> 1, "r" -> 1), FilterOrder.Interleaved).filter(_.telescopeConfig.purpose === Sky)
    val far   = sky.map(s => Offset.P.signedDecimalArcseconds.get(s.telescopeConfig.offset.p) > 450)
    // the last segment comes first, and within it the last filter
    assertEquals(sky.map(_.filter), List("r", "g", "r", "g"))
    assertEquals(far, List(true, true, false, false))

  test("round-up off stops the object exposures but finishes the sky"):
    val stops = run(objectThenSky, List("J" -> 12), roundUp = false)
    assertEquals(counts(stops), (12, 15))
    assertEquals(stops.takeRight(7).map(_.telescopeConfig.purpose), List.fill(2)(Object) ++ List.fill(5)(Sky))

  test("round-up off skips later object segments"):
    val stops = run(
      pattern(objectThenSky.generators.toList*)(seg(0, Object, 2), seg(1, Sky, 1), seg(0, Object, 2)),
      List("J" -> 5),
      roundUp = false
    )
    assertEquals(stops.map(_.telescopeConfig.purpose), List(Object, Object, Sky, Object, Object, Object, Sky))

  test("two object generators in one cycle"):
    val g0    = grid(FixedGridShape.TwoByTwo)
    val g1    = grid(FixedGridShape.TwoByTwoCenter, at(100))
    val stops = run(
      pattern(g0, g1, grid(FixedGridShape.TwoByTwo, at(300)))(seg(0, Object, 2), seg(1, Object, 3), seg(2, Sky, 1)),
      List("J" -> 10)
    )
    def alone(g: PatternGenerator, n: Int): List[Offset] =
      run(pattern(g)(seg(0, Object, n)), List("J" -> n)).map(_.telescopeConfig.offset)
    val obj   = stops.filter(_.telescopeConfig.purpose === Object).map(_.telescopeConfig.offset)
    assertEquals(counts(stops), (10, 2))
    assertEquals(atoms(stops), 2)
    // each generator carries on from where its last segment stopped
    assertEquals(obj.take(2) ++ obj.slice(5, 7), alone(g0, 4))
    assertEquals(obj.slice(2, 5) ++ obj.slice(7, 10), alone(g1, 6))

  test("exposures per offset"):
    val pat = pattern(random())(all(0))
    assertEquals(run(pat, List("J" -> 7), e = 3, roundUp = false).map(_.exposures), List(3, 3, 1))
    assertEquals(run(pat, List("J" -> 7), e = 3).map(_.exposures), List(3, 3, 3))
    // sky positions get one exposure unless the segment says otherwise
    assertEquals(counts(run(objectThenSky, List("J" -> 12), e = 3)), (15, 5))

  test("exposures per offset of a segment"):
    val gs  = List(grid(FixedGridShape.TwoByTwoCenter), grid(FixedGridShape.TwoByTwoCenter, at(300)))
    val pat = pattern(gs*)(seg(0, Object, 5), seg(1, Sky, 2).copy(exposuresPerOffset = p(3).some))
    val sky = run(pat, List("J" -> 15), e = 3).filter(_.telescopeConfig.purpose === Sky)
    assertEquals(sky.map(_.exposures), List(3, 3))
    assertEquals(sky.map(_.telescopeConfig.offset).distinct.size, 2)
    // on the object it replaces the observation's
    val obj = pattern(gs*)(seg(0, Object, 2).copy(exposuresPerOffset = p(2).some), seg(1, Sky, 1))
    assertEquals(run(obj, List("J" -> 4), e = 5).map(_.exposures), List(2, 2, 1))
    val bracket = (b: Option[PosInt]) =>
      Pattern.skyBracket(_ => 0, NonEmptyList.of(seg(1, Sky, 2).copy(exposuresPerOffset = b), all(0), seg(2, Sky, 2)))
    assertEquals(bracket(none).map(_.value), 2.some)
    assertEquals(bracket(p(2).some), none)

  test("no generator: object at the base position, no sky"):
    val stops = run(pattern(NoOffsets, NoOffsets)(seg(1, Sky, 2), all(0), seg(1, Sky, 2)), List("J" -> 3))
    assertEquals(stops.map(_.telescopeConfig), List.fill(3)(TelescopeConfig.Default))
    assert(stops.forall(_.atom.isEmpty))

  test("guiding"):
    val explicit = Enumerated(NonEmptyList.of(
      TelescopeConfig(at(1), StepGuideState.Disabled, Object),
      TelescopeConfig(at(2), StepGuideState.Enabled, Object)
    ))
    val stops    = run(pattern(explicit, random())(seg(0, Sky, 2), seg(1, Object, 1), Segment(1, Sky, StepGuideState.Enabled.some, p(1).some)), List("J" -> 1))
    assertEquals(stops.map(_.telescopeConfig.guiding), List(StepGuideState.Disabled, StepGuideState.Enabled, StepGuideState.Enabled, StepGuideState.Enabled))
    assertEquals(stops.map(_.telescopeConfig.purpose), List(Sky, Sky, Object, Sky))

  // The three tests below are Flamingos 2 observations made with the old OT.

  private def pq(pArcsec: Int, qArcsec: Int): Offset =
    Offset(Offset.P(arcsec(pArcsec)), Offset.Q(arcsec(qArcsec)))

  private def list(guide: StepGuideState, os: Offset*): PatternGenerator =
    Enumerated(NonEmptyList.fromListUnsafe(os.toList.map(TelescopeConfig(_, guide, Object))))

  private val corners: List[Offset]    = List(pq(-15, -15), pq(15, 15), pq(-15, 15), pq(15, -15))
  private val skyCorners: List[Offset] = List(pq(285, 285), pq(315, 315), pq(285, 315), pq(315, 285))

  test("OT GS-2025B-Q-417-68: alternating object and sky in three filters"):
    val pat   = pattern(list(StepGuideState.Enabled, corners*), list(StepGuideState.Disabled, skyCorners*))(
      seg(0, Object, 1), seg(1, Sky, 1)
    )
    val stops = run(pat, List("J", "H", "K").tupleRight(4))
    val cycle = corners.zip(skyCorners).flatMap: (o, s) =>
      List(TelescopeConfig(o, StepGuideState.Enabled, Object), TelescopeConfig(s, StepGuideState.Disabled, Sky))
    assertEquals(stops.map(_.filter), List("J", "H", "K").flatMap(List.fill(8)(_)))
    assertEquals(stops.map(_.telescopeConfig), cycle ++ cycle ++ cycle)

  test("OT GS-2026B-Q-136-56: two exposures at each object and sky position"):
    // a sky position gets one exposure, so each one is listed twice
    val pat   = pattern(
      list(StepGuideState.Enabled, corners*),
      list(StepGuideState.Disabled, skyCorners.flatMap(o => List(o, o))*)
    )(seg(0, Object, 1), seg(1, Sky, 2))
    val stops = run(pat, List("J" -> 8), e = 2)
    assertEquals(counts(stops), (8, 8))
    assertEquals(
      stops.map(s => (s.telescopeConfig.offset, s.exposures)),
      corners.zip(skyCorners).flatMap((o, s) => List((o, 2), (s, 1), (s, 1)))
    )

  test("OT GS-2026A-Q-126-8: random object, then random sky, in 11 cycles"):
    val stops = run(pattern(random(), random(pq(360, 360)))(seg(0, Object, 4), seg(1, Sky, 5)), List("K" -> 132), e = 3)
    assertEquals(counts(stops), (132, 55))
    assertEquals(atoms(stops), 11)
    assertEquals(stops.take(9).map(s => (s.telescopeConfig.purpose, s.exposures)), List.fill(4)((Object, 3)) ++ List.fill(5)((Sky, 1)))
    assertEquals(stops.map(_.telescopeConfig.offset).distinct.size, 99)
    assert(stops.forall(s => (s.telescopeConfig.guiding === StepGuideState.Enabled) === (s.telescopeConfig.purpose === Object)))

  test("same input, same output"):
    val pat = pattern(random(), spiral(at(300)))(seg(0, Object, 4), seg(1, Sky, 2))
    assertEquals(run(pat, List("J" -> 9, "K" -> 5)), run(pat, List("J" -> 9, "K" -> 5)))

  test("a pattern with an all segment is a single pass"):
    val gs = List(random(), random(at(300)))
    assert(Pattern.from(gs, List(seg(1, Sky, 1), all(0), seg(1, Sky, 2))).exists:
      case Pattern.SinglePass(_, b, a, af) => b.size === 1 && a.isAll && af.size === 1
      case _                               => false
    )
    assert(Pattern.from(gs, List(seg(0, Object, 1), seg(1, Sky, 1))).exists:
      case Pattern.Repeating(_, _) => true
      case _                       => false
    )

  test("invalid patterns"):
    val gs = List(random(), random(at(300)))
    def invalid(ss: Segment*): Unit = assert(Pattern.from(gs, ss.toList).isLeft, ss.toString)
    invalid()
    invalid(seg(1, Sky, 2))
    invalid(seg(2, Object, 1))
    invalid(all(0), all(1))
    invalid(seg(0, Object, 1), Segment(1, Sky, none, none))
    invalid(all(0), seg(1, Object, 1))
    assert(Pattern.from(Nil, List(all(0))).isLeft)
    assert(
      Pattern.from(
        List(Enumerated(NonEmptyList.one(TelescopeConfig.Default))),
        List(Segment(0, Object, StepGuideState.Enabled.some, none))
      ).isLeft
    )

  test("sky bracket"):
    def bracket(same: Boolean, ss: Segment*): Option[Int] =
      Pattern.skyBracket[Int](i => if same && i === 2 then 1 else i, NonEmptyList.fromListUnsafe(ss.toList)).map(_.value)

    assertEquals(bracket(true, all(0)), 0.some)
    assertEquals(bracket(true, seg(1, Sky, 2), all(0), seg(2, Sky, 2)), 2.some)
    assertEquals(bracket(false, seg(1, Sky, 2), all(0), seg(2, Sky, 2)), none)
    assertEquals(bracket(true, seg(1, Sky, 2), all(0), seg(2, Sky, 3)), none)
    assertEquals(bracket(true, seg(1, Sky, 2), all(0), seg(1, Sky, 2)), none)
    assertEquals(bracket(true, all(1)), none)
    assertEquals(bracket(true, seg(0, Object, 4)), none)
    assertEquals(bracket(true, all(0).copy(guiding = StepGuideState.Disabled.some)), none)
    assertEquals(bracket(true, all(0).copy(guiding = StepGuideState.Enabled.some)), 0.some)
