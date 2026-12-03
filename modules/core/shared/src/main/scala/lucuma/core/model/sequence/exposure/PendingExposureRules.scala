// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.sequence.exposure

import cats.syntax.all.*
import lucuma.core.enums.ObserveClass
import lucuma.core.enums.ScorpioFilter
import lucuma.core.model.ConstraintSet
import lucuma.core.model.sequence.Step
import lucuma.core.model.sequence.StepConfig
import lucuma.core.model.sequence.flamingos2.Flamingos2DynamicConfig
import lucuma.core.model.sequence.ghost.GhostDynamicConfig
import lucuma.core.model.sequence.gmos.DynamicConfig
import lucuma.core.model.sequence.gmos.GmosCcdMode
import lucuma.core.model.sequence.gmos.GmosNodAndShuffle
import lucuma.core.model.sequence.gnirs.GnirsDynamicConfig
import lucuma.core.model.sequence.igrins2.Igrins2DynamicConfig
import lucuma.core.model.sequence.scorpio.ScorpioDynamicConfig
import lucuma.core.util.TimeSpan

/**
 * Finds the exposure times in a sequence step and the rules each must meet,
 * by passing the relevant parts of the step's configuration to
 * `ExposureRules`.  Use `ExposureRules.check` to check a step, so
 * that every caller applies the rules the same way.
 */
trait PendingExposureRules[D]:
  def pendingRules(step: Step[D], ctx: PendingExposureRules.Context): List[(TimeSpan, List[ExposureRule])]

object PendingExposureRules:

  def apply[D](using ev: PendingExposureRules[D]): PendingExposureRules[D] = ev

  /**
   * Observation-wide information that rules may depend on, beyond the step
   * itself.
   */
  final case class Context(
    constraints:       ConstraintSet,
    gmosNodAndShuffle: Option[GmosNodAndShuffle]
  )

  given PendingExposureRules[Flamingos2DynamicConfig] = (step, _) =>
    List(step.instrumentConfig.exposure -> ExposureRules.flamingos2(step.instrumentConfig.readMode))

  given PendingExposureRules[GhostDynamicConfig] = (step, _) =>
    List(
      step.instrumentConfig.red.value.exposureTime  -> ExposureRules.ghostRed,
      step.instrumentConfig.blue.value.exposureTime -> ExposureRules.ghostBlue
    )

  // GMOS North and South differ only in their filter type and rules.  Imaging
  // exposures are science steps with neither a grating nor a focal plane unit;
  // `ExposureRules` decides which of them to check for saturation.  In a nod &
  // shuffle observation only science and dark steps nod and shuffle; its
  // acquisition steps are science steps too, told apart by their class.
  private def gmos[F](
    step:               Step[?],
    ctx:                Context,
    exposure:           TimeSpan,
    readout:            GmosCcdMode,
    filter:             Option[F],
    hasGrating:         Boolean,
    hasFpu:             Boolean,
    subexposureRules:   List[ExposureRule],
    nodAndShuffleRules: List[ExposureRule]
  )(rules: Option[ExposureRules.GmosImaging[F]] => List[ExposureRule]): List[(TimeSpan, List[ExposureRule])] =
    val isScience        = step.stepConfig === StepConfig.Science
    val isAcquisition    = step.observeClass === ObserveClass.Acquisition
    val isNodAndShuffled = (isScience && !isAcquisition) || step.stepConfig === StepConfig.Dark
    ctx.gmosNodAndShuffle.filter(_ => isNodAndShuffled) match
      case Some(nodAndShuffle) =>
        List(
          GmosNodAndShuffle.subexposureTime(exposure) -> subexposureRules,
          nodAndShuffle.elapsedTime(exposure)         -> nodAndShuffleRules
        )
      case None                =>
        val imaging = Option.when(isScience && !hasGrating && !hasFpu):
          ExposureRules.GmosImaging(step.observeClass, filter, readout.xBin, readout.yBin, readout.ampGain)
        List(exposure -> rules(imaging))

  given PendingExposureRules[DynamicConfig.GmosNorth] = (step, ctx) =>
    val d = step.instrumentConfig
    gmos(step, ctx, d.exposure, d.readout, d.filter, d.gratingConfig.isDefined, d.fpu.isDefined, ExposureRules.gmosNorthSubexposure, ExposureRules.gmosNorthNodAndShuffle):
      ExposureRules.gmosNorth(_, ctx.constraints.skyBackground)

  given PendingExposureRules[DynamicConfig.GmosSouth] = (step, ctx) =>
    val d = step.instrumentConfig
    gmos(step, ctx, d.exposure, d.readout, d.filter, d.gratingConfig.isDefined, d.fpu.isDefined, ExposureRules.gmosSouthSubexposure, ExposureRules.gmosSouthNodAndShuffle):
      ExposureRules.gmosSouth(_, ctx.constraints.skyBackground)

  given PendingExposureRules[GnirsDynamicConfig] = (step, _) =>
    List(step.instrumentConfig.exposure -> ExposureRules.gnirs(step.instrumentConfig.readMode))

  given PendingExposureRules[Igrins2DynamicConfig] = (step, _) =>
    List(step.instrumentConfig.exposure -> ExposureRules.igrins2(step.observeClass))

  given PendingExposureRules[ScorpioDynamicConfig] = (step, _) =>
    val d = step.instrumentConfig
    List(
      ScorpioFilter.G  -> d.g,
      ScorpioFilter.R  -> d.r,
      ScorpioFilter.I  -> d.i,
      ScorpioFilter.Z  -> d.z,
      ScorpioFilter.Y  -> d.y,
      ScorpioFilter.J  -> d.j,
      ScorpioFilter.H  -> d.h,
      ScorpioFilter.Ks -> d.ks
    ).collect:
      case (filter, Some(channel)) => channel.exposureTime -> ExposureRules.scorpio(filter)
