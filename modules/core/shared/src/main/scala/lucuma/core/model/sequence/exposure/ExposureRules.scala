// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.sequence.exposure

import cats.syntax.all.*
import eu.timepit.refined.types.string.NonEmptyString
import lucuma.core.enums.Flamingos2ReadMode
import lucuma.core.enums.GmosAmpGain
import lucuma.core.enums.GmosNorthFilter
import lucuma.core.enums.GmosSouthFilter
import lucuma.core.enums.GmosXBinning
import lucuma.core.enums.GmosYBinning
import lucuma.core.enums.GnirsReadMode
import lucuma.core.enums.ObserveClass
import lucuma.core.enums.ScienceMode
import lucuma.core.enums.ScorpioArm
import lucuma.core.enums.ScorpioFilter
import lucuma.core.enums.SkyBackground
import lucuma.core.model.sequence.Step
import lucuma.core.model.sequence.StepConfig
import lucuma.core.model.sequence.StepViolation
import lucuma.core.model.sequence.exposure.ExposureRule.Severity
import lucuma.core.model.sequence.ghost.MaxExposureTime as GhostMaxExposureTime
import lucuma.core.model.sequence.ghost.MaxWarningExposureTime as GhostMaxWarningExposureTime
import lucuma.core.model.sequence.ghost.MinExposureTime as GhostMinExposureTime
import lucuma.core.model.sequence.gmos.BackgroundSaturation
import lucuma.core.model.sequence.gmos.MaxWarningExposureTime as GmosMaxWarningExposureTime
import lucuma.core.model.sequence.gmos.MinExposureTime as GmosMinExposureTime
import lucuma.core.model.sequence.igrins2.MaxRecommendedExposureTime as Igrins2MaxRecommendedExposureTime
import lucuma.core.model.sequence.igrins2.MinExposureTime as Igrins2MinExposureTime
import lucuma.core.model.sequence.igrins2.SvcMaxExposureTime as Igrins2SvcMaxExposureTime
import lucuma.core.model.sequence.igrins2.SvcMinExposureTime as Igrins2SvcMinExposureTime
import lucuma.core.model.sequence.scorpio.VisMinExposureTime as ScorpioVisMinExposureTime
import lucuma.core.util.Enumerated
import lucuma.core.util.TimeSpan

/**
 * The exposure time rules for each instrument, as functions of just the
 * configuration they depend on.  `PendingExposureRules` applies them to
 * sequence steps; an editor can call them directly with what it knows, before
 * there is a step to check.
 */
object ExposureRules:

  val CosmicRays: NonEmptyString =
    nes("due to cosmic ray contamination")

  val ReadNoise: NonEmptyString =
    nes("where a lower read noise mode is normally used")

  val SkySaturation: NonEmptyString =
    nes("due to sky background saturation")

  private def nes(s: String): NonEmptyString =
    NonEmptyString.unsafeFrom(s)

  /**
   * The violations of `rules` by an exposure of `time` with the given observe
   * class.  Errors are reported if there are any.  Otherwise warnings are
   * reported, but for science exposures alone, so calibrations and
   * acquisitions are only checked for errors.  Use this to check an exposure
   * time against rules from here directly, so that the rules are applied in
   * the same way as for a sequence step.
   */
  def check(
    rules:        List[ExposureRule],
    time:         TimeSpan,
    observeClass: ObserveClass
  ): List[StepViolation] =
    val (errorRules, warningRules) = rules.partition(_.isError)
    errorRules.flatMap(_.check(time)) match
      case Nil if observeClass === ObserveClass.Science => warningRules.flatMap(_.check(time))
      case errors                                       => errors

  /**
   * The violations in a step, as for the exposure time version.  Bias steps
   * are skipped since they take no exposure.
   */
  def check[D: PendingExposureRules](
    step: Step[D],
    ctx:  PendingExposureRules.Context
  ): List[StepViolation] =
    step.stepConfig match
      case StepConfig.Bias => Nil
      case _               =>
        PendingExposureRules[D].pendingRules(step, ctx).flatMap: (time, rules) =>
          check(rules, time, step.observeClass)

  // Flamingos 2

  private val flamingos2Rules: Map[Flamingos2ReadMode, List[ExposureRule]] =
    Enumerated[Flamingos2ReadMode].all.fproduct: readMode =>
      val subject = nes(s"Flamingos 2 ${readMode.shortName.toLowerCase} read mode")
      List(
        ExposureRule.Limits(subject, none, Severity.Error,   ExposureTimeLimits.fromMin(readMode.minimumExposureTime)),
        ExposureRule.WholeSeconds(nes("Flamingos 2")),
        ExposureRule.Limits(subject, none, Severity.Warning, ExposureTimeLimits.fromMin(readMode.recommendedExposureTime))
      )
    .toMap

  def flamingos2(readMode: Flamingos2ReadMode): List[ExposureRule] =
    flamingos2Rules(readMode)

  // GHOST, the same for each camera

  private def ghostCamera(camera: String): List[ExposureRule] =
    val subject = nes(s"the GHOST $camera camera")
    List(
      ExposureRule.Limits(subject, none,            Severity.Error,   ExposureTimeLimits.unsafeFromMinMax(GhostMinExposureTime, GhostMaxExposureTime)),
      ExposureRule.Limits(subject, CosmicRays.some, Severity.Warning, ExposureTimeLimits.fromMax(GhostMaxWarningExposureTime))
    )

  val ghostRed: List[ExposureRule]  = ghostCamera("red")
  val ghostBlue: List[ExposureRule] = ghostCamera("blue")

  // GMOS

  /**
   * What the GMOS sky background saturation check needs to know about an
   * imaging exposure.  Only low gain science imaging is checked; as in OCS,
   * acquisitions are not.
   */
  final case class GmosImaging[F](
    observeClass: ObserveClass,
    filter:       Option[F],
    xBin:         GmosXBinning,
    yBin:         GmosYBinning,
    ampGain:      GmosAmpGain
  )

  // The rules for every GMOS exposure, the same for each step and so built
  // once per site.
  private def gmosDetectorRules(instrument: NonEmptyString): List[ExposureRule] =
    List(
      ExposureRule.Limits(instrument, none, Severity.Error, ExposureTimeLimits.fromMin(GmosMinExposureTime)),
      ExposureRule.WholeSeconds(instrument)
    )

  private def gmosCosmicRayRule(subject: NonEmptyString): ExposureRule =
    ExposureRule.Limits(subject, CosmicRays.some, Severity.Warning, ExposureTimeLimits.fromMax(GmosMaxWarningExposureTime))

  private def gmosBaseRules(instrument: NonEmptyString): List[ExposureRule] =
    gmosDetectorRules(instrument) :+ gmosCosmicRayRule(instrument)

  // The detector is only read out once every cycle is done.
  private def gmosNodAndShuffleRules(instrument: NonEmptyString): List[ExposureRule] =
    List(gmosCosmicRayRule(nes(s"$instrument nod & shuffle exposures, counting every cycle and its overhead,")))

  private val GmosNorthName: NonEmptyString     = nes("GMOS North")
  private val gmosNorthBase: List[ExposureRule] = gmosBaseRules(GmosNorthName)

  private val GmosSouthName: NonEmptyString     = nes("GMOS South")
  private val gmosSouthBase: List[ExposureRule] = gmosBaseRules(GmosSouthName)

  private def gmosSubexposureRules(instrument: NonEmptyString): List[ExposureRule] =
    gmosDetectorRules(nes(s"$instrument nod & shuffle sub-exposures, half the exposure time,"))

  /**
   * GMOS North rules for a sub-exposure of a nod & shuffle step, which is what
   * the detector takes, see `GmosNodAndShuffle.subexposureTime`.  Cosmic rays
   * limit the whole exposure instead, see `gmosNorthNodAndShuffle`.
   */
  val gmosNorthSubexposure: List[ExposureRule] = gmosSubexposureRules(GmosNorthName)

  /**
   * GMOS North rules for the elapsed time of a nod & shuffle step, see
   * `GmosNodAndShuffle.elapsedTime`.
   */
  val gmosNorthNodAndShuffle: List[ExposureRule] = gmosNodAndShuffleRules(GmosNorthName)

  /** As for `gmosNorthSubexposure`. */
  val gmosSouthSubexposure: List[ExposureRule] = gmosSubexposureRules(GmosSouthName)

  /** As for `gmosNorthNodAndShuffle`. */
  val gmosSouthNodAndShuffle: List[ExposureRule] = gmosNodAndShuffleRules(GmosSouthName)

  // The sky background saturation rules for an imaging exposure, which depend
  // on the step.  GMOS North and South differ only in their filters and
  // saturation times.  The saturation time is for unbinned pixels; a binned
  // pixel collects background from xBin × yBin of them.  Exposures past half
  // the saturation time merit a warning.
  private def gmosSkyRules[F](
    instrument: NonEmptyString,
    saturation: Map[F, BackgroundSaturation.Row],
    filterName: F => String,
    imaging:    Option[GmosImaging[F]],
    sky:        SkyBackground
  ): List[ExposureRule] =
    (for
      img     <- imaging
      if img.observeClass === ObserveClass.Science && img.ampGain === GmosAmpGain.Low
      f       <- img.filter
      row     <- saturation.get(f)
      sat     <- row.get(sky)
      x        = img.xBin.value.count.value.toLong
      y        = img.yBin.value.count.value.toLong
      limit    = sat.toMicroseconds / (x * y)
      subject  = nes(s"$instrument ${filterName(f)} imaging with ${x}x$y binning under a ${sky.label} sky")
    yield List(
      ExposureRule.Limits(subject, SkySaturation.some, Severity.Error,   ExposureTimeLimits.fromMax(TimeSpan.unsafeFromMicroseconds(limit))),
      ExposureRule.Limits(subject, SkySaturation.some, Severity.Warning, ExposureTimeLimits.fromMax(TimeSpan.unsafeFromMicroseconds(limit / 2)))
    )).orEmpty

  /**
   * GMOS North rules.  Pass `imaging` for an imaging exposure, which is also
   * checked for sky background saturation when it is science class and the
   * filter has a saturation time.
   */
  def gmosNorth(imaging: Option[GmosImaging[GmosNorthFilter]], sky: SkyBackground): List[ExposureRule] =
    gmosNorthBase ++ gmosSkyRules(GmosNorthName, BackgroundSaturation.North, _.shortName, imaging, sky)

  /** GMOS South rules, as for `gmosNorth`. */
  def gmosSouth(imaging: Option[GmosImaging[GmosSouthFilter]], sky: SkyBackground): List[ExposureRule] =
    gmosSouthBase ++ gmosSkyRules(GmosSouthName, BackgroundSaturation.South, _.shortName, imaging, sky)

  // GNIRS

  private val gnirsRules: Map[GnirsReadMode, List[ExposureRule]] =
    Enumerated[GnirsReadMode].all.fproduct: readMode =>
      val subject = nes(s"GNIRS ${readMode.shortName.toLowerCase} read mode")
      ExposureRule.Limits(subject, none, Severity.Error, ExposureTimeLimits.fromMin(readMode.minimumExposureTime)) ::
        readMode.maximumWarningExposureTime.toList.map: t =>
          ExposureRule.Limits(subject, ReadNoise.some, Severity.Warning, ExposureTimeLimits.fromMax(t))
    .toMap

  def gnirs(readMode: GnirsReadMode): List[ExposureRule] =
    gnirsRules(readMode)

  // Any exposure the shortest read mode can take is legal when none is chosen.
  private val gnirsAutoMinimum: List[ExposureRule] =
    gnirsRules(GnirsReadMode.VeryBright).filter(_.isError)

  // Imaging stays on Bright however long the exposure.
  private val gnirsImagingAuto: List[ExposureRule] =
    gnirsAutoMinimum ++ gnirsRules(GnirsReadMode.Bright).filterNot(_.isError)

  /**
   * GNIRS rules for an exposure with no read mode chosen, to check an
   * exposure time before it is known.  A rule cannot depend on the exposure
   * time, so these are the rules an exposure can break in the read mode
   * `GnirsReadMode.auto` picks for it: checking a time against them is the
   * same as checking it against `gnirs(GnirsReadMode.auto(scienceMode, time))`.
   * Spectroscopy has no warning, since a longer exposure moves on to a lower
   * read noise mode.
   */
  def gnirsAuto(scienceMode: ScienceMode): List[ExposureRule] =
    scienceMode match
      case ScienceMode.Spectroscopy => gnirsAutoMinimum
      case ScienceMode.Imaging      => gnirsImagingAuto

  // IGRINS-2

  // The spectrograph, used for science and calibration exposures.
  private val igrins2Spectrograph: List[ExposureRule] =
    List(
      ExposureRule.Limits(nes("IGRINS-2"), none, Severity.Error,   ExposureTimeLimits.fromMin(Igrins2MinExposureTime)),
      ExposureRule.Limits(nes("IGRINS-2"), none, Severity.Warning, ExposureTimeLimits.fromMax(Igrins2MaxRecommendedExposureTime))
    )

  // The slit viewing camera, used for acquisition exposures.
  private val igrins2Svc: List[ExposureRule] =
    List(
      ExposureRule.Limits(nes("the IGRINS-2 slit viewing camera"), none, Severity.Error, ExposureTimeLimits.unsafeFromMinMax(Igrins2SvcMinExposureTime, Igrins2SvcMaxExposureTime))
    )

  /**
   * IGRINS-2 rules.  Acquisitions are taken with the slit viewing camera,
   * everything else with the spectrograph.
   */
  def igrins2(observeClass: ObserveClass): List[ExposureRule] =
    if observeClass === ObserveClass.Acquisition then igrins2Svc
    else igrins2Spectrograph

  // SCORPIO

  // Only the VIS shutter minimum is known so far, the NIR channels have no rules yet.
  private val scorpioRules: Map[ScorpioFilter, List[ExposureRule]] =
    Enumerated[ScorpioFilter].all.fproduct: filter =>
      filter.arm match
        case ScorpioArm.Vis =>
          List(
            ExposureRule.Limits(nes(s"the SCORPIO ${filter.shortName} channel"), none, Severity.Error, ExposureTimeLimits.fromMin(ScorpioVisMinExposureTime))
          )
        case ScorpioArm.Ir  => Nil
    .toMap

  /**
   * SCORPIO rules for the detector behind `filter`.
   */
  def scorpio(filter: ScorpioFilter): List[ExposureRule] =
    scorpioRules(filter)
