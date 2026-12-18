// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.sequence.gmos

import cats.Eq
import cats.syntax.all.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.GmosNodAndShufflePreset
import lucuma.core.enums.GmosYBinning
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.core.enums.UseElectronicOffsetting
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.model.mos.MosNodAndShuffle
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.TelescopeConfigSpec
import lucuma.core.syntax.timespan.*
import lucuma.core.util.Enumerated
import lucuma.core.util.TimeSpan
import monocle.Focus
import monocle.Lens

/**
 * GMOS nod & shuffle as the user configures it: an explicit value for whatever
 * should not take its default.  The defaults are those of the preset the
 * observing mode starts with (the first of `GmosNodAndShufflePreset.ForLongSlit`,
 * `ForMos` or `ForIfu`) and the rest of the observation.  `resolve` turns it into
 * the `GmosNodAndShuffle` a sequence runs with.
 *
 * @param explicitTelescopeConfigA        nod position A
 * @param explicitTelescopeConfigB        nod position B
 * @param explicitUseElectronicOffsetting whether to nod with electronic offsets
 * @param explicitShuffleOffset           shuffle distance in unbinned detector rows
 * @param explicitTimePerPosition         exposure at each nod position of each cycle
 * @param explicitShuffleCycles           number of nod cycles in a step
 */
final case class GmosNodAndShuffleConfig(
  explicitTelescopeConfigA:        Option[TelescopeConfigSpec],
  explicitTelescopeConfigB:        Option[TelescopeConfigSpec],
  explicitUseElectronicOffsetting: Option[UseElectronicOffsetting],
  explicitShuffleOffset:           Option[PosInt],
  explicitTimePerPosition:         Option[TimeSpan],
  explicitShuffleCycles:           Option[PosInt]
):
  import GmosNodAndShuffleConfig.*

  def telescopeConfigA(preset: GmosNodAndShufflePreset, mask: Option[MosNodAndShuffle]): Option[TelescopeConfig] =
    explicitTelescopeConfigA.map(resolvePosition).orElse(positions(preset, mask).map(_._1))

  def telescopeConfigB(preset: GmosNodAndShufflePreset, mask: Option[MosNodAndShuffle]): Option[TelescopeConfig] =
    explicitTelescopeConfigB.map(resolvePosition).orElse(positions(preset, mask).map(_._2))

  /**
   * The nod & shuffle a sequence runs with, and the exposure of its steps.
   *
   * A step's exposure, its time per position and its cycles depend on each
   * other: step exposure = 2 x time per position x cycles.  Where the step's
   * exposure is given (`stepTime`, from a time and count exposure mode), the
   * cycles are the explicit ones or those that bring the time per position
   * closest to the configured one, and the time per position is what those
   * cycles leave, rounded to an even number of seconds: each nod exposes for
   * half of it.  The step then runs for the closest time to `stepTime` that
   * the rounding allows.  Otherwise the time per position stands and the
   * cycles are the explicit ones or the most that the cosmic ray limit allows.
   *
   * @param preset   the preset the observing mode starts with
   * @param detector shuffle distance of the detector, in unbinned rows
   * @param mask     the nod & shuffle design of the MOS mask, if any
   * @param stepTime exposure of one whole step, where the user sets it
   */
  def resolve(
    preset:   GmosNodAndShufflePreset,
    detector: PosInt,
    mask:     Option[MosNodAndShuffle],
    stepTime: Option[TimeSpan]
  ): Either[String, Resolved] =
    def missing(what: String): String =
      s"The ${preset.longName} nod & shuffle preset has no $what for this mask: set it explicitly."

    val timePerPosition: TimeSpan = explicitTimePerPosition.getOrElse(DefaultTimePerPosition)

    for
      a <- telescopeConfigA(preset, mask).toRight(missing("nod position A"))
      b <- telescopeConfigB(preset, mask).toRight(missing("nod position B"))
      s <- explicitShuffleOffset.orElse(shuffleOffset(preset, detector, mask)).toRight(missing("shuffle distance"))
      e  = explicitUseElectronicOffsetting.getOrElse(useElectronicOffsetting(a, b))
      c  = explicitShuffleCycles.getOrElse(stepTime.fold(maxCycles(timePerPosition, e))(cyclesFor(_, timePerPosition)))
      t  = stepTime.fold(timePerPosition)(timePerPositionFor(_, c))
    yield Resolved(GmosNodAndShuffle(a, b, e, s, c), t)

object GmosNodAndShuffleConfig:

  /**
   * @param nodAndShuffle   what the sequence runs with
   * @param timePerPosition exposure of each step: the time at each nod
   *                        position of each cycle
   */
  final case class Resolved(
    nodAndShuffle:   GmosNodAndShuffle,
    timePerPosition: TimeSpan
  ):
    /** Open shutter time of a step. */
    def stepTime: TimeSpan =
      nodAndShuffle.exposureTime(timePerPosition)

    /** Time from the start of a step's first cycle to the end of its last. */
    def elapsedTime: TimeSpan =
      nodAndShuffle.elapsedTime(timePerPosition)

  object Resolved:
    given Eq[Resolved] =
      Eq.by(r => (r.nodAndShuffle, r.timePerPosition))

  /** Nothing set explicitly. */
  val Default: GmosNodAndShuffleConfig =
    GmosNodAndShuffleConfig(none, none, none, none, none, none)

  val DefaultTimePerPosition: TimeSpan =
    60.secTimeSpan

  /**
   * The nod positions a preset stands for.  The MOS micro shuffle preset nods
   * by a quarter of the slit length of the `mask`, so it has none for a mask
   * of another design.
   */
  def positions(preset: GmosNodAndShufflePreset, mask: Option[MosNodAndShuffle]): Option[(TelescopeConfig, TelescopeConfig)] =
    preset match
      case GmosNodAndShufflePreset.LongSlitNodAlongSlitCompact  =>
        (onObject(-LongSlitCompactNod), onObject(LongSlitCompactNod)).some
      case GmosNodAndShufflePreset.LongSlitNodAlongSlitExtended =>
        (onObject(-LongSlitExtendedNod), onObject(LongSlitExtendedNod)).some
      case GmosNodAndShufflePreset.MosMicroShuffleNodAlongSlit  =>
        microShuffle(mask, MosMicroShuffleNod)(_.slitLength.toMicroarcseconds / 4)
          .map(nod => (onObject(-nod), onObject(nod)))
      case GmosNodAndShufflePreset.LongSlitNodToSky             |
           GmosNodAndShufflePreset.MosNodToSky                  =>
        (TelescopeConfig.Default, TelescopeConfig(offset(SkyNod, SkyNod), StepGuideState.Disabled, OffsetPurpose.Sky)).some
      case GmosNodAndShufflePreset.Ifu                          =>
        (TelescopeConfig.Default, TelescopeConfig(offset(0L, IfuNod), StepGuideState.Disabled, OffsetPurpose.Sky)).some

  /**
   * The default shuffle distance: the detector's own for long slit, the mask's
   * for MOS.
   */
  def shuffleOffset(preset: GmosNodAndShufflePreset, detector: PosInt, mask: Option[MosNodAndShuffle]): Option[PosInt] =
    preset match
      case GmosNodAndShufflePreset.LongSlitNodAlongSlitCompact  |
           GmosNodAndShufflePreset.LongSlitNodAlongSlitExtended |
           GmosNodAndShufflePreset.LongSlitNodToSky             =>
        detector.some
      case GmosNodAndShufflePreset.MosMicroShuffleNodAlongSlit  =>
        microShuffle(mask, MosMicroShuffleOffset.value)(_.shuffleDistance).flatMap(PosInt.from(_).toOption)
      case GmosNodAndShufflePreset.MosNodToSky                  =>
        mask.flatMap(maskShuffleOffset)
      case GmosNodAndShufflePreset.Ifu                          =>
        IfuShuffleOffset.some

  /**
   * The default Y binning under nod & shuffle: unbinned for the IFU, the
   * binning the mask was designed for in MOS.  Empty where the mode's own
   * default applies.
   */
  def yBinning(preset: GmosNodAndShufflePreset, mask: Option[MosNodAndShuffle]): Option[GmosYBinning] =
    preset match
      case GmosNodAndShufflePreset.Ifu                          =>
        GmosYBinning.One.some
      case GmosNodAndShufflePreset.MosMicroShuffleNodAlongSlit  =>
        mask.flatMap(MosNodAndShuffle.microShuffle.getOption).flatMap(m => yBinning(m.binning))
      case GmosNodAndShufflePreset.MosNodToSky                  =>
        mask.flatMap(maskYBinning)
      case GmosNodAndShufflePreset.LongSlitNodAlongSlitCompact  |
           GmosNodAndShufflePreset.LongSlitNodAlongSlitExtended |
           GmosNodAndShufflePreset.LongSlitNodToSky             =>
        none

  /**
   * Whether to nod with electronic offsets by default: when the target stays
   * in the slit, at both positions, and the nod is short enough.
   */
  def useElectronicOffsetting(telescopeConfigA: TelescopeConfig, telescopeConfigB: TelescopeConfig): UseElectronicOffsetting =
    UseElectronicOffsetting(
      telescopeConfigA.purpose === OffsetPurpose.Object &&
        telescopeConfigB.purpose === OffsetPurpose.Object &&
        telescopeConfigA.offset.distance(telescopeConfigB.offset).toMicroarcseconds <= GmosNodAndShuffle.MaxElectronicOffsetNodDistance.toMicroarcseconds
    )

  private val PositionsPerCycle: Long = 2L

  // Each nod exposes for half the time per position, in whole seconds.
  private val TimePerPositionUnit: TimeSpan = 2.secTimeSpan

  // Nods in q, in microarcseconds.
  private val LongSlitCompactNod: Long  =  5_000_000L
  private val LongSlitExtendedNod: Long = 15_000_000L
  private val MosMicroShuffleNod: Long  =    750_000L
  private val IfuNod: Long              = 15_000_000L
  private val SkyNod: Long              = 60_000_000L

  private val MosMicroShuffleOffset: PosInt = PosInt.unsafeFrom(64)
  private val IfuShuffleOffset: PosInt      = PosInt.unsafeFrom(285)

  private def offset(pμas: Long, qμas: Long): Offset =
    Offset(Offset.P(Angle.fromMicroarcseconds(pμas)), Offset.Q(Angle.fromMicroarcseconds(qμas)))

  private def onObject(qμas: Long): TelescopeConfig =
    TelescopeConfig(offset(0L, qμas), StepGuideState.Enabled, OffsetPurpose.Object)

  // GMOS has no modeled science aperture, so a position without an explicit
  // purpose is on the object.
  private def resolvePosition(spec: TelescopeConfigSpec): TelescopeConfig =
    spec.toTelescopeConfig(_ => OffsetPurpose.Object)

  // A value of the micro shuffle preset: `beforeMask` until a mask is attached,
  // then what its micro shuffle design gives.  Empty for a mask of another
  // design, so that the preset never mixes its own values with that mask's.
  private def microShuffle[A](mask: Option[MosNodAndShuffle], beforeMask: A)(
    fromMask: MosNodAndShuffle.MicroShuffle => A
  ): Option[A] =
    mask.fold(beforeMask.some)(MosNodAndShuffle.microShuffle.getOption(_).map(fromMask))

  private def maskShuffleOffset(mask: MosNodAndShuffle): Option[PosInt] =
    mask.designShuffleDistance.flatMap(PosInt.from(_).toOption)

  private def yBinning(count: Int): Option[GmosYBinning] =
    Enumerated[GmosYBinning].all.find(_.value.count.value === count)

  private def maskYBinning(mask: MosNodAndShuffle): Option[GmosYBinning] =
    mask.designBinning.flatMap(yBinning)

  /**
   * Whether a step can run with `timePerPosition`: an even number of whole
   * seconds, since each nod exposes for half of it.
   */
  def isTimePerPositionValid(timePerPosition: TimeSpan): Boolean =
    timePerPosition.toMicroseconds > 0L &&
      timePerPosition.toMicroseconds % TimePerPositionUnit.toMicroseconds === 0L

  /**
   * The most cycles of `timePerPosition` that keep a step within the cosmic
   * ray limit, counting every cycle and its overhead.  At least one.
   */
  def maxCycles(timePerPosition: TimeSpan, useElectronicOffsetting: UseElectronicOffsetting): PosInt =
    val overhead: TimeSpan = useElectronicOffsetting.fold(NodAndShuffleElectronicOffsetCycleOverhead, NodAndShuffleCycleOverhead)
    val cycle: Long        = PositionsPerCycle * timePerPosition.toMicroseconds + overhead.toMicroseconds
    PosInt.unsafeFrom((MaxWarningExposureTime.toMicroseconds / cycle).toInt.max(1))

  /** The cycles of `timePerPosition` that come closest to `stepTime`.  At least one. */
  def cyclesFor(stepTime: TimeSpan, timePerPosition: TimeSpan): PosInt =
    val cycle: Long = (PositionsPerCycle * timePerPosition.toMicroseconds).max(1L)
    PosInt.unsafeFrom(((stepTime.toMicroseconds + cycle / 2) / cycle).min(Int.MaxValue.toLong).toInt.max(1))

  /**
   * The time per position that brings `cycles` closest to `stepTime`, in an
   * even number of whole seconds: each nod exposes for half of it.  At least
   * two seconds.
   */
  def timePerPositionFor(stepTime: TimeSpan, cycles: PosInt): TimeSpan =
    val exact: Long = stepTime.toMicroseconds / (PositionsPerCycle * cycles.value)
    val even: Long  = TimePerPositionUnit.toMicroseconds
    TimeSpan.unsafeFromMicroseconds(((exact + even / 2) / even).max(1L) * even)

  given Eq[GmosNodAndShuffleConfig] =
    Eq.by: c =>
      (
        c.explicitTelescopeConfigA,
        c.explicitTelescopeConfigB,
        c.explicitUseElectronicOffsetting,
        c.explicitShuffleOffset,
        c.explicitTimePerPosition,
        c.explicitShuffleCycles
      )

  /** @group Optics */
  val explicitTelescopeConfigA: Lens[GmosNodAndShuffleConfig, Option[TelescopeConfigSpec]] =
    Focus[GmosNodAndShuffleConfig](_.explicitTelescopeConfigA)

  /** @group Optics */
  val explicitTelescopeConfigB: Lens[GmosNodAndShuffleConfig, Option[TelescopeConfigSpec]] =
    Focus[GmosNodAndShuffleConfig](_.explicitTelescopeConfigB)

  /** @group Optics */
  val explicitUseElectronicOffsetting: Lens[GmosNodAndShuffleConfig, Option[UseElectronicOffsetting]] =
    Focus[GmosNodAndShuffleConfig](_.explicitUseElectronicOffsetting)

  /** @group Optics */
  val explicitShuffleOffset: Lens[GmosNodAndShuffleConfig, Option[PosInt]] =
    Focus[GmosNodAndShuffleConfig](_.explicitShuffleOffset)

  /** @group Optics */
  val explicitTimePerPosition: Lens[GmosNodAndShuffleConfig, Option[TimeSpan]] =
    Focus[GmosNodAndShuffleConfig](_.explicitTimePerPosition)

  /** @group Optics */
  val explicitShuffleCycles: Lens[GmosNodAndShuffleConfig, Option[PosInt]] =
    Focus[GmosNodAndShuffleConfig](_.explicitShuffleCycles)
