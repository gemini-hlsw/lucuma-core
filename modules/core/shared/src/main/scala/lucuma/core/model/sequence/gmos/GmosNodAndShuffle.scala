// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.sequence.gmos

import cats.Eq
import cats.syntax.all.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.GmosYBinning
import lucuma.core.enums.ObserveClass
import lucuma.core.enums.UseElectronicOffsetting
import lucuma.core.math.Angle
import lucuma.core.model.sequence.StepConfig
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.util.TimeSpan
import monocle.Focus
import monocle.Lens

/**
 * GMOS nod & shuffle configuration.  In each cycle the telescope nods between
 * positions A and B while the detector shuffles the charge by `shuffleOffset`
 * rows.  A cycle visits B, A, A, B, a sub-exposure of half the step's exposure
 * time at each, so it exposes for the step's exposure time at each position.
 *
 * @param telescopeConfigA nod position A: its offset, whether to guide there
 *                         and whether it is on the object or on sky
 * @param telescopeConfigB nod position B, as for `telescopeConfigA`
 * @param shuffleOffset    shuffle distance in unbinned detector rows
 * @param shuffleCycles    number of nod cycles in an exposure
 */
final case class GmosNodAndShuffle(
  telescopeConfigA:        TelescopeConfig,
  telescopeConfigB:        TelescopeConfig,
  useElectronicOffsetting: UseElectronicOffsetting,
  shuffleOffset:           PosInt,
  shuffleCycles:           PosInt
):

  def nodDistance: Angle =
    telescopeConfigA.offset.distance(telescopeConfigB.offset)

  /**
   * Whether the nod is short enough for electronic offsetting, regardless of
   * whether it is requested.
   */
  def allowsElectronicOffsetting: Boolean =
    nodDistance.toMicroarcseconds <= GmosNodAndShuffle.MaxElectronicOffsetNodDistance.toMicroarcseconds

  /** The shuffle distance on sky for a detector with the given pixel size. */
  def shuffleAngle(pixelSize: Angle): Angle =
    Angle.fromMicroarcseconds(pixelSize.toMicroarcseconds * shuffleOffset.value)

  /** The detector shuffles binned rows, so it cannot split one. */
  def isShuffleOffsetValid(yBin: GmosYBinning): Boolean =
    shuffleOffset.value % yBin.value.count.value === 0

  /** Overhead of each cycle, on top of its exposures. */
  def cycleOverhead: TimeSpan =
    useElectronicOffsetting.fold(NodAndShuffleElectronicOffsetCycleOverhead, NodAndShuffleCycleOverhead)

  /**
   * Open shutter time of a step whose exposure time (at each nod position, in
   * each cycle) is `exposure`.
   */
  def exposureTime(exposure: TimeSpan): TimeSpan =
    exposure *| BigDecimal(GmosNodAndShuffle.PositionsPerCycle.toLong * shuffleCycles.value)

  /**
   * Time from the start of the first cycle to the end of the last one, which
   * is how long the detector collects cosmic rays before it is read out.
   */
  def elapsedTime(exposure: TimeSpan): TimeSpan =
    exposureTime(exposure) +| (cycleOverhead *| shuffleCycles.value)

object GmosNodAndShuffle:

  private val PositionsPerCycle: Int      = 2
  private val SubexposuresPerPosition: Int = 2

  /**
   * What the detector is asked to expose for at each visit to a nod position,
   * given the step's exposure time.
   */
  def subexposureTime(exposure: TimeSpan): TimeSpan =
    TimeSpan.unsafeFromMicroseconds(exposure.toMicroseconds / SubexposuresPerPosition)

  /**
   * Whether a step of a nod & shuffle observation nods and shuffles.  Its
   * science and dark steps do.  Its acquisition steps, which are science steps
   * too and are told apart by their class, and its flats and arcs are taken as
   * plain exposures.
   */
  def appliesTo(stepConfig: StepConfig, observeClass: ObserveClass): Boolean =
    (stepConfig === StepConfig.Science && observeClass =!= ObserveClass.Acquisition) ||
      stepConfig === StepConfig.Dark

  /** Longest nod that electronic offsetting can follow. */
  val MaxElectronicOffsetNodDistance: Angle =
    Angle.fromMicroarcseconds(2_000_000L)

  /**
   * The shuffle distance closest to `angle` for a detector with the given
   * pixel size, rounded up to a whole number of binned rows.  Empty if `angle`
   * is less than half a pixel.
   */
  def shuffleOffsetFromAngle(angle: Angle, pixelSize: Angle, yBin: GmosYBinning): Option[PosInt] =
    val bin: Long  = yBin.value.count.value.toLong
    val rows: Long = Math.round(angle.toMicroarcseconds.toDouble / pixelSize.toMicroarcseconds.toDouble)
    val binned: Long = (rows + bin - 1) / bin * bin
    Option.when(rows > 0 && binned <= Int.MaxValue)(binned.toInt).flatMap(PosInt.from(_).toOption)

  given Eq[GmosNodAndShuffle] =
    Eq.by(x => (x.telescopeConfigA, x.telescopeConfigB, x.useElectronicOffsetting, x.shuffleOffset, x.shuffleCycles))

  /** @group Optics */
  val telescopeConfigA: Lens[GmosNodAndShuffle, TelescopeConfig] =
    Focus[GmosNodAndShuffle](_.telescopeConfigA)

  /** @group Optics */
  val telescopeConfigB: Lens[GmosNodAndShuffle, TelescopeConfig] =
    Focus[GmosNodAndShuffle](_.telescopeConfigB)

  /** @group Optics */
  val useElectronicOffsetting: Lens[GmosNodAndShuffle, UseElectronicOffsetting] =
    Focus[GmosNodAndShuffle](_.useElectronicOffsetting)

  /** @group Optics */
  val shuffleOffset: Lens[GmosNodAndShuffle, PosInt] =
    Focus[GmosNodAndShuffle](_.shuffleOffset)

  /** @group Optics */
  val shuffleCycles: Lens[GmosNodAndShuffle, PosInt] =
    Focus[GmosNodAndShuffle](_.shuffleCycles)
