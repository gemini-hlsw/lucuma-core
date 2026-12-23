// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.sequence.gmos

import cats.kernel.laws.discipline.*
import cats.syntax.all.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.scalacheck.numeric.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.GmosNodAndShufflePreset
import lucuma.core.enums.GmosYBinning
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.core.enums.UseElectronicOffsetting
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.math.arb.ArbRefined
import lucuma.core.model.mos.MosNodAndShuffle
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.TelescopeConfigSpec
import lucuma.core.model.sequence.arb.ArbTelescopeConfigSpec
import lucuma.core.model.sequence.gmos.arb.*
import lucuma.core.syntax.timespan.*
import lucuma.core.util.TimeSpan
import lucuma.core.util.arb.ArbNewType
import lucuma.core.util.arb.ArbTimeSpan
import monocle.law.discipline.*
import munit.*
import org.scalacheck.Prop.forAll

final class GmosNodAndShuffleConfigSuite extends DisciplineSuite:
  import ArbGmosNodAndShuffleConfig.given
  import ArbNewType.given
  import ArbRefined.given
  import ArbTelescopeConfigSpec.given
  import ArbTimeSpan.given

  checkAll("Eq[GmosNodAndShuffleConfig]",                             EqTests[GmosNodAndShuffleConfig].eqv)
  checkAll("GmosNodAndShuffleConfig.explicitTelescopeConfigA",        LensTests(GmosNodAndShuffleConfig.explicitTelescopeConfigA))
  checkAll("GmosNodAndShuffleConfig.explicitTelescopeConfigB",        LensTests(GmosNodAndShuffleConfig.explicitTelescopeConfigB))
  checkAll("GmosNodAndShuffleConfig.explicitUseElectronicOffsetting", LensTests(GmosNodAndShuffleConfig.explicitUseElectronicOffsetting))
  checkAll("GmosNodAndShuffleConfig.explicitShuffleOffset",           LensTests(GmosNodAndShuffleConfig.explicitShuffleOffset))
  checkAll("GmosNodAndShuffleConfig.explicitTimePerPosition",         LensTests(GmosNodAndShuffleConfig.explicitTimePerPosition))
  checkAll("GmosNodAndShuffleConfig.explicitShuffleCycles",           LensTests(GmosNodAndShuffleConfig.explicitShuffleCycles))

  private val Detector: PosInt = PosInt.unsafeFrom(1392)

  private def offset(pArcsec: Int, qArcsec: BigDecimal): Offset =
    Offset(
      Offset.P(Angle.fromMicroarcseconds(pArcsec * 1_000_000L)),
      Offset.Q(Angle.fromMicroarcseconds((qArcsec * 1_000_000).toLong))
    )

  private def onObject(qArcsec: BigDecimal): TelescopeConfig =
    TelescopeConfig(offset(0, qArcsec), StepGuideState.Enabled, OffsetPurpose.Object)

  private val Sky: TelescopeConfig =
    TelescopeConfig(offset(60, 60), StepGuideState.Disabled, OffsetPurpose.Sky)

  private val Default: GmosNodAndShuffleConfig =
    GmosNodAndShuffleConfig.Default

  private def spec(config: TelescopeConfig): Option[TelescopeConfigSpec] =
    config.toTelescopeConfigSpec.some

  // What picking a preset writes: its positions, explicitly.
  private def picked(preset: GmosNodAndShufflePreset, mask: Option[MosNodAndShuffle] = none): GmosNodAndShuffleConfig =
    GmosNodAndShuffleConfig.positions(preset, mask).fold(fail(s"no positions for $preset")): (a, b) =>
      Default.copy(explicitTelescopeConfigA = spec(a), explicitTelescopeConfigB = spec(b))

  private def resolved(
    config:   GmosNodAndShuffleConfig,
    preset:   GmosNodAndShufflePreset  = GmosNodAndShufflePreset.LongSlitNodAlongSlitCompact,
    mask:     Option[MosNodAndShuffle] = none,
    stepTime: Option[TimeSpan]         = none
  ): GmosNodAndShuffleConfig.Resolved =
    config.resolve(preset, Detector, mask, stepTime).fold(m => fail(m), identity)

  private def expected(
    a:      TelescopeConfig,
    b:      TelescopeConfig,
    e:      Boolean,
    offset: Int,
    cycles: Int,
    time:   TimeSpan = 60.secTimeSpan
  ): GmosNodAndShuffleConfig.Resolved =
    GmosNodAndShuffleConfig.Resolved(
      GmosNodAndShuffle(a, b, UseElectronicOffsetting(e), PosInt.unsafeFrom(offset), PosInt.unsafeFrom(cycles)),
      time
    )

  test("each mode starts with its first preset"):
    assertEquals(GmosNodAndShufflePreset.ForLongSlit.head, GmosNodAndShufflePreset.LongSlitNodAlongSlitCompact)
    assertEquals(GmosNodAndShufflePreset.ForMos.head, GmosNodAndShufflePreset.MosMicroShuffleNodAlongSlit)
    assertEquals(GmosNodAndShufflePreset.ForIfu.head, GmosNodAndShufflePreset.Ifu)

  // 1200 s / (2 x 60 s + 36 s) = 7.7
  test("long slit defaults: nod along slit, compact object"):
    assertEquals(resolved(Default), expected(onObject(-5), onObject(5), false, 1392, 7))

  test("long slit, nod along slit, extended object: its positions and nothing else"):
    assertEquals(
      resolved(picked(GmosNodAndShufflePreset.LongSlitNodAlongSlitExtended)),
      expected(onObject(-15), onObject(15), false, 1392, 7)
    )

  test("presets of a mode have distinct short names"):
    List(GmosNodAndShufflePreset.ForLongSlit, GmosNodAndShufflePreset.ForMos, GmosNodAndShufflePreset.ForIfu).foreach: presets =>
      assertEquals(presets.map(_.shortName).distinct.size, presets.size)

  test("long slit, nod to sky: its positions and nothing else"):
    assertEquals(
      resolved(picked(GmosNodAndShufflePreset.LongSlitNodToSky)),
      expected(TelescopeConfig.Default, Sky, false, 1392, 7)
    )

  // Electronic offsetting: 1200 s / (2 x 60 s + 23.2 s) = 8.4
  test("MOS defaults before a mask is attached"):
    assertEquals(
      resolved(Default, GmosNodAndShufflePreset.MosMicroShuffleNodAlongSlit),
      expected(onObject(BigDecimal("-0.75")), onObject(BigDecimal("0.75")), true, 64, 8)
    )

  test("MOS defaults follow the mask"):
    val mask: MosNodAndShuffle =
      MosNodAndShuffle.MicroShuffle(100, 2, Angle.fromMicroarcseconds(3_200_000L))
    assertEquals(
      resolved(Default, GmosNodAndShufflePreset.MosMicroShuffleNodAlongSlit, mask.some),
      expected(onObject(BigDecimal("-0.8")), onObject(BigDecimal("0.8")), true, 100, 8)
    )

  test("MOS, a long nod is not electronic"):
    val mask: MosNodAndShuffle =
      MosNodAndShuffle.MicroShuffle(100, 2, Angle.fromMicroarcseconds(8_000_000L))
    assertEquals(
      resolved(Default, GmosNodAndShufflePreset.MosMicroShuffleNodAlongSlit, mask.some),
      expected(onObject(-2), onObject(2), false, 100, 7)
    )

  test("MOS micro shuffle takes nothing from a mask of another design"):
    val band: MosNodAndShuffle     = MosNodAndShuffle.BandShuffle(700, 2, 700, 0)
    val micro: GmosNodAndShufflePreset = GmosNodAndShufflePreset.MosMicroShuffleNodAlongSlit
    assertEquals(GmosNodAndShuffleConfig.positions(micro, band.some), none)
    assertEquals(GmosNodAndShuffleConfig.shuffleOffset(micro, Detector, band.some), none)
    assertEquals(GmosNodAndShuffleConfig.yBinning(micro, band.some), none)
    assert(Default.resolve(micro, Detector, band.some, none).isLeft)
    assert(Default.resolve(micro, Detector, MosNodAndShuffle.None.some, none).isLeft)

  test("MOS with another mask design resolves once its values are explicit"):
    val band: MosNodAndShuffle = MosNodAndShuffle.BandShuffle(700, 2, 700, 0)
    val config: GmosNodAndShuffleConfig =
      Default.copy(
        explicitTelescopeConfigA = spec(onObject(-1)),
        explicitTelescopeConfigB = spec(onObject(1)),
        explicitShuffleOffset    = PosInt.unsafeFrom(700).some
      )
    assertEquals(
      resolved(config, GmosNodAndShufflePreset.MosMicroShuffleNodAlongSlit, band.some),
      expected(onObject(-1), onObject(1), true, 700, 8)
    )

  test("MOS, nod to sky: its positions, the rest from the mode's defaults"):
    val mask: MosNodAndShuffle = MosNodAndShuffle.MicroShuffle(100, 2, Angle.fromMicroarcseconds(3_200_000L))
    assertEquals(
      resolved(picked(GmosNodAndShufflePreset.MosNodToSky), GmosNodAndShufflePreset.MosMicroShuffleNodAlongSlit, mask.some),
      expected(TelescopeConfig.Default, Sky, false, 100, 7)
    )

  test("IFU defaults"):
    assertEquals(
      resolved(Default, GmosNodAndShufflePreset.Ifu),
      expected(
        TelescopeConfig.Default,
        TelescopeConfig(offset(0, 15), StepGuideState.Disabled, OffsetPurpose.Sky),
        false,
        285,
        7
      )
    )

  test("Y binning: unbinned for the IFU, the mask's for MOS, the mode's elsewhere"):
    val micro: MosNodAndShuffle = MosNodAndShuffle.MicroShuffle(100, 2, Angle.fromMicroarcseconds(3_200_000L))
    val band: MosNodAndShuffle  = MosNodAndShuffle.BandShuffle(700, 4, 700, 0)
    def yBin(preset: GmosNodAndShufflePreset, mask: Option[MosNodAndShuffle]): Option[GmosYBinning] =
      GmosNodAndShuffleConfig.yBinning(preset, mask)

    assertEquals(yBin(GmosNodAndShufflePreset.Ifu, none), GmosYBinning.One.some)
    assertEquals(yBin(GmosNodAndShufflePreset.MosMicroShuffleNodAlongSlit, micro.some), GmosYBinning.Two.some)
    assertEquals(yBin(GmosNodAndShufflePreset.MosNodToSky, band.some), GmosYBinning.Four.some)
    assertEquals(yBin(GmosNodAndShufflePreset.MosNodToSky, none), none)
    assertEquals(yBin(GmosNodAndShufflePreset.LongSlitNodAlongSlitCompact, none), none)
    assertEquals(yBin(GmosNodAndShufflePreset.LongSlitNodAlongSlitExtended, none), none)
    assertEquals(yBin(GmosNodAndShufflePreset.LongSlitNodToSky, micro.some), none)

  test("explicit values replace the defaults"):
    val config: GmosNodAndShuffleConfig =
      Default.copy(
        explicitTelescopeConfigA = TelescopeConfigSpec(offset(0, -1), StepGuideState.Enabled, none).some,
        explicitTelescopeConfigB = TelescopeConfigSpec(offset(0, 1), StepGuideState.Enabled, none).some,
        explicitShuffleOffset    = PosInt.unsafeFrom(696).some
      )
    // A ±1" nod on the object defaults to electronic offsetting.
    assertEquals(resolved(config), expected(onObject(-1), onObject(1), true, 696, 8))

  test("a short nod to sky is not electronic"):
    val sky: TelescopeConfig = TelescopeConfig(offset(0, 1), StepGuideState.Disabled, OffsetPurpose.Sky)
    val config: GmosNodAndShuffleConfig =
      Default.copy(explicitTelescopeConfigA = spec(TelescopeConfig.Default), explicitTelescopeConfigB = spec(sky))
    assertEquals(resolved(config), expected(TelescopeConfig.Default, sky, false, 1392, 7))

  // 1200 s / (2 x 30 s + 36 s) = 12.5
  test("without a step time, the cycles follow from the time per position"):
    assertEquals(
      resolved(Default.copy(explicitTimePerPosition = 30.secTimeSpan.some)),
      expected(onObject(-5), onObject(5), false, 1392, 12, 30.secTimeSpan)
    )

  test("without a step time, explicit cycles stand"):
    assertEquals(
      resolved(Default.copy(explicitShuffleCycles = PosInt.unsafeFrom(3).some)),
      expected(onObject(-5), onObject(5), false, 1392, 3)
    )

  // 600 s / (2 x 60 s) = 5
  test("a step time: the cycles follow from the time per position"):
    val r: GmosNodAndShuffleConfig.Resolved = resolved(Default, stepTime = 600.secTimeSpan.some)
    assertEquals(r, expected(onObject(-5), onObject(5), false, 1392, 5))
    assertEquals(r.stepTime, 600.secTimeSpan)

  // 500 s / (2 x 60 s) = 4.2, so 4 cycles of 62.5 s, which rounds to 62 s
  test("a step time: the time per position is an even number of seconds"):
    val r: GmosNodAndShuffleConfig.Resolved = resolved(Default, stepTime = 500.secTimeSpan.some)
    assertEquals(r, expected(onObject(-5), onObject(5), false, 1392, 4, 62.secTimeSpan))
    assertEquals(r.stepTime, 496.secTimeSpan)

  // 3 cycles of 63 s: halfway between 62 s and 64 s
  test("a step time: an odd time per position rounds up"):
    val r: GmosNodAndShuffleConfig.Resolved = resolved(Default, stepTime = 378.secTimeSpan.some)
    assertEquals(r, expected(onObject(-5), onObject(5), false, 1392, 3, 64.secTimeSpan))

  // 600 s / (2 x 30 s) = 10
  test("a step time: an explicit time per position sets the cycles"):
    assertEquals(
      resolved(Default.copy(explicitTimePerPosition = 30.secTimeSpan.some), stepTime = 600.secTimeSpan.some),
      expected(onObject(-5), onObject(5), false, 1392, 10, 30.secTimeSpan)
    )

  test("a step time: explicit cycles set the time per position"):
    assertEquals(
      resolved(Default.copy(explicitShuffleCycles = PosInt.unsafeFrom(10).some), stepTime = 600.secTimeSpan.some),
      expected(onObject(-5), onObject(5), false, 1392, 10, 30.secTimeSpan)
    )

  test("a step time: at least one cycle of two seconds per position"):
    assertEquals(
      resolved(Default, stepTime = 1.secTimeSpan.some),
      expected(onObject(-5), onObject(5), false, 1392, 1, 2.secTimeSpan)
    )
    assertEquals(
      resolved(Default.copy(explicitShuffleCycles = PosInt.unsafeFrom(10).some), stepTime = 5.secTimeSpan.some),
      expected(onObject(-5), onObject(5), false, 1392, 10, 2.secTimeSpan)
    )

  test("the time per position of a step time is always an even number of seconds"):
    forAll: (stepTime: TimeSpan, cycles: PosInt) =>
      val time: TimeSpan = GmosNodAndShuffleConfig.timePerPositionFor(stepTime, cycles)
      assert(time >= 2.secTimeSpan)
      assertEquals(time.toMicroseconds % 2_000_000L, 0L)

  test("elapsed time counts the cycle overheads"):
    val r: GmosNodAndShuffleConfig.Resolved = resolved(Default)
    // 7 cycles x (2 x 60 s + 36 s)
    assertEquals(r.stepTime, 840.secTimeSpan)
    assertEquals(r.elapsedTime, 1092.secTimeSpan)

  test("a time per position is valid as an even number of whole seconds"):
    assert(GmosNodAndShuffleConfig.isTimePerPositionValid(60.secTimeSpan))
    assert(GmosNodAndShuffleConfig.isTimePerPositionValid(2.secTimeSpan))
    assert(!GmosNodAndShuffleConfig.isTimePerPositionValid(61.secTimeSpan))
    assert(!GmosNodAndShuffleConfig.isTimePerPositionValid(60500.msTimeSpan))
    assert(!GmosNodAndShuffleConfig.isTimePerPositionValid(TimeSpan.Zero))

  test("the time per position of a step time is valid"):
    forAll: (stepTime: TimeSpan, cycles: PosInt) =>
      assert(GmosNodAndShuffleConfig.isTimePerPositionValid(GmosNodAndShuffleConfig.timePerPositionFor(stepTime, cycles)))
