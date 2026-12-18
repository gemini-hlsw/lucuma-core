// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.sequence.gmos

import cats.kernel.laws.discipline.*
import cats.syntax.all.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.scalacheck.numeric.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.GmosBinning
import lucuma.core.enums.GmosNorthDetector
import lucuma.core.enums.GmosYBinning
import lucuma.core.enums.ObserveClass
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.core.enums.TrackType
import lucuma.core.enums.UseElectronicOffsetting
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.math.arb.ArbRefined
import lucuma.core.math.syntax.int.*
import lucuma.core.model.mos.MosNodAndShuffle
import lucuma.core.model.sequence.StepConfig
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.arb.ArbStepConfig
import lucuma.core.model.sequence.arb.ArbTelescopeConfig
import lucuma.core.model.sequence.gmos.arb.*
import lucuma.core.syntax.timespan.*
import lucuma.core.util.Enumerated
import lucuma.core.util.arb.ArbEnumerated
import lucuma.core.util.arb.ArbNewType
import monocle.law.discipline.*
import munit.*
import org.scalacheck.Prop.*

final class GmosNodAndShuffleSuite extends DisciplineSuite:
  import ArbEnumerated.given
  import ArbNewType.given
  import ArbStepConfig.given
  import ArbTelescopeConfig.given
  import ArbGmosNodAndShuffle.given
  import ArbRefined.given

  checkAll("Eq[GmosNodAndShuffle]",                     EqTests[GmosNodAndShuffle].eqv)
  checkAll("GmosNodAndShuffle.telescopeConfigA",        LensTests(GmosNodAndShuffle.telescopeConfigA))
  checkAll("GmosNodAndShuffle.telescopeConfigB",        LensTests(GmosNodAndShuffle.telescopeConfigB))
  checkAll("GmosNodAndShuffle.useElectronicOffsetting", LensTests(GmosNodAndShuffle.useElectronicOffsetting))
  checkAll("GmosNodAndShuffle.shuffleOffset",           LensTests(GmosNodAndShuffle.shuffleOffset))
  checkAll("GmosNodAndShuffle.shuffleCycles",           LensTests(GmosNodAndShuffle.shuffleCycles))

  private val Hamamatsu: GmosNorthDetector =
    GmosNorthDetector.Hamamatsu

  private def position(q: Int, purpose: OffsetPurpose = OffsetPurpose.Object): TelescopeConfig =
    TelescopeConfig(Offset(0.arcsec.p, q.arcsec.q), purpose.defaultGuiding, purpose)

  private def nodAndShuffle(
    q:                       Int                     = 2,
    useElectronicOffsetting: UseElectronicOffsetting = UseElectronicOffsetting.False,
    rows:                    Int                     = Hamamatsu.shuffleOffset.value.value,
    cycles:                  Int                     = 10
  ): GmosNodAndShuffle =
    GmosNodAndShuffle(position(0), position(q), useElectronicOffsetting, PosInt.unsafeFrom(rows), PosInt.unsafeFrom(cycles))

  private def yBin(binning: GmosBinning): GmosYBinning =
    GmosYBinning(binning)

  test("a nod position can be an unguided sky position"):
    val sky = position(15, OffsetPurpose.Sky)
    assertEquals(sky.guiding, StepGuideState.Disabled)
    assertEquals(GmosNodAndShuffle.telescopeConfigB.replace(sky)(nodAndShuffle()).telescopeConfigB, sky)

  test("electronic offsetting follows nods of up to 2 arcsec"):
    assert(nodAndShuffle(q = 2).allowsElectronicOffsetting)
    assert(!nodAndShuffle(q = 3).allowsElectronicOffsetting)

  test("the detector default shuffle is valid for every Y binning"):
    GmosBinning.values.foreach: b =>
      assert(nodAndShuffle().isShuffleOffsetValid(yBin(b)), b.toString)

  test("a shuffle that splits a binned row is not valid"):
    assert(nodAndShuffle(rows = 63).isShuffleOffsetValid(yBin(GmosBinning.One)))
    assert(!nodAndShuffle(rows = 63).isShuffleOffsetValid(yBin(GmosBinning.Two)))

  test("shuffle distance on sky"):
    assertEquals(nodAndShuffle(rows = 63).shuffleAngle(Hamamatsu.pixelSize), Angle.fromMicroarcseconds(63L * Hamamatsu.pixelSize.toMicroarcseconds))

  test("shuffle rows from a distance on sky round up to a whole binned row"):
    val fiveArcsec = Angle.fromMicroarcseconds(5_000_000L)
    assertEquals(GmosNodAndShuffle.shuffleOffsetFromAngle(fiveArcsec, Hamamatsu.pixelSize, yBin(GmosBinning.One)).map(_.value), 62.some)
    assertEquals(GmosNodAndShuffle.shuffleOffsetFromAngle(fiveArcsec, Hamamatsu.pixelSize, yBin(GmosBinning.Four)).map(_.value), 64.some)
    assertEquals(GmosNodAndShuffle.shuffleOffsetFromAngle(Angle.Angle0, Hamamatsu.pixelSize, yBin(GmosBinning.One)), none)

  test("a sub-exposure is half the exposure time"):
    assertEquals(GmosNodAndShuffle.subexposureTime(61.secTimeSpan), 30500.msTimeSpan)

  // OCS PlannedTimeTest: 10 cycles of 90 s at each position.
  test("each cycle exposes at both positions and adds its overhead"):
    assertEquals(nodAndShuffle().exposureTime(90.secTimeSpan), 1800.secTimeSpan)
    assertEquals(nodAndShuffle().elapsedTime(90.secTimeSpan), 2160.secTimeSpan)
    assertEquals(nodAndShuffle(useElectronicOffsetting = UseElectronicOffsetting.True).elapsedTime(90.secTimeSpan), 2032.secTimeSpan)

  test("only science and dark steps nod and shuffle"):
    assert(GmosNodAndShuffle.appliesTo(StepConfig.Science, ObserveClass.Science))
    assert(!GmosNodAndShuffle.appliesTo(StepConfig.Science, ObserveClass.Acquisition))
    assert(!GmosNodAndShuffle.appliesTo(StepConfig.Bias, ObserveClass.DayCal))
    Enumerated[ObserveClass].all.foreach: observeClass =>
      assert(GmosNodAndShuffle.appliesTo(StepConfig.Dark, observeClass))

  property("flats and arcs are taken without nod & shuffle"):
    forAll: (gcal: StepConfig.Gcal, observeClass: ObserveClass) =>
      assert(!GmosNodAndShuffle.appliesTo(gcal, observeClass))

  test("equal positions are not a nod"):
    assert(nodAndShuffle(q = 2).hasNod)
    assert(!nodAndShuffle(q = 0).hasNod)

  test("electronic offsetting is valid only for a nod it can follow"):
    assert(nodAndShuffle(q = 2, useElectronicOffsetting = UseElectronicOffsetting.True).isElectronicOffsettingValid)
    assert(!nodAndShuffle(q = 3, useElectronicOffsetting = UseElectronicOffsetting.True).isElectronicOffsettingValid)
    assert(nodAndShuffle(q = 3).isElectronicOffsettingValid)

  test("a MOS setup matches the shuffle distance and Y binning of its mask"):
    val micro: MosNodAndShuffle = MosNodAndShuffle.MicroShuffle(64, 2, Angle.fromMicroarcseconds(3_200_000L))
    val band: MosNodAndShuffle  = MosNodAndShuffle.BandShuffle(700, 1, 700, 0)
    assert(nodAndShuffle(rows = 64).matchesMask(micro, yBin(GmosBinning.Two)))
    assert(!nodAndShuffle(rows = 62).matchesMask(micro, yBin(GmosBinning.Two)))
    assert(!nodAndShuffle(rows = 64).matchesMask(micro, yBin(GmosBinning.One)))
    assert(nodAndShuffle(rows = 700).matchesMask(band, yBin(GmosBinning.One)))
    assert(!nodAndShuffle(rows = 700).matchesMask(MosNodAndShuffle.None, yBin(GmosBinning.One)))

  test("only masks designed for nod & shuffle have a shuffle distance and a binning"):
    val micro: MosNodAndShuffle = MosNodAndShuffle.MicroShuffle(64, 2, Angle.fromMicroarcseconds(3_200_000L))
    assert(micro.isNodAndShuffle)
    assertEquals(micro.designShuffleDistance, 64.some)
    assertEquals(micro.designBinning, 2.some)
    assert(!MosNodAndShuffle.None.isNodAndShuffle)
    assertEquals(MosNodAndShuffle.None.designShuffleDistance, none)
    assertEquals(MosNodAndShuffle.None.designBinning, none)

  test("a dark shuffles as its science does, at rest and unguided"):
    val science: GmosNodAndShuffle = nodAndShuffle(q = 2, useElectronicOffsetting = UseElectronicOffsetting.True, rows = 64, cycles = 7)
    val dark: GmosNodAndShuffle    = science.forDark
    assertEquals(dark.shuffleOffset, science.shuffleOffset)
    assertEquals(dark.shuffleCycles, science.shuffleCycles)
    assertEquals(dark.exposureTime(60.secTimeSpan), science.exposureTime(60.secTimeSpan))
    assert(!dark.hasNod)
    assertEquals(dark.telescopeConfigA.offset, Offset.Zero)
    assertEquals(dark.telescopeConfigA.guiding, StepGuideState.Disabled)
    assertEquals(dark.telescopeConfigB, dark.telescopeConfigA)
    assertEquals(dark.forDark, dark)

  test("nod & shuffle is offered for sidereal targets only"):
    assert(GmosNodAndShuffle.isAvailableFor(TrackType.Sidereal))
    assert(!GmosNodAndShuffle.isAvailableFor(TrackType.Nonsidereal))
