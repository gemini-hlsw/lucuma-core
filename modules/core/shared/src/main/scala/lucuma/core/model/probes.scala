// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model

import cats.syntax.all.*
import lucuma.core.enums.AltairMode
import lucuma.core.enums.DaytimeCalibrationObservingModeType
import lucuma.core.enums.ExchangeObservingModeType
import lucuma.core.enums.FacilityObservingModeType
import lucuma.core.enums.GuideProbe
import lucuma.core.enums.Instrument
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.PWFSGuideProbe
import lucuma.core.enums.TrackType
import lucuma.core.enums.VisitorObservingModeType
import lucuma.core.util.Enumerated

import scala.collection.immutable.SortedSet

trait probes:

  private given Ordering[GuideProbe] = GuideProbe.Preference.toOrdering

  private val Pwfs: SortedSet[GuideProbe] =
    SortedSet.from(Enumerated[PWFSGuideProbe].all)

  /**
   * Probes AGS has geometry for in the given observing mode, i.e. the probes a
   * user may legitimately pick when overriding the automatic choice made by
   * `defaultGuideProbe`.  Ordered best-first, see `GuideProbe.Preference`.
   *
   * Behind Altair the probe is fixed to the one holding its natural guide
   * star, and Altair only supports GNIRS.
   *
   * With GMOS nod & shuffle on (`nodAndShuffle`), only the GMOS OIWFS guides.
   *
   * `GuideProbe.Unguided` is never in this set, so it is never a default.
   */
  def allowedProbes(
    observingMode: ObservingModeType,
    altair:        Option[AltairMode] = None,
    nodAndShuffle: Boolean = false
  ): SortedSet[GuideProbe] =
    val isGnirs: Boolean             =
      ObservingModeType.toFacility.getOption(observingMode).exists(_.instrument === Instrument.Gnirs)
    val allowed: SortedSet[GuideProbe] =
      altair match
        case Some(mode) if isGnirs => SortedSet(mode.guideProbe)
        case Some(_)               => SortedSet.empty
        case None                  =>
          observingMode match
            // Exchange and daytime calibration observations have no guided target.
            case _: DaytimeCalibrationObservingModeType => SortedSet.empty
            case _: ExchangeObservingModeType           => SortedSet.empty
            case _: VisitorObservingModeType            => Pwfs
            case m: FacilityObservingModeType           => facilityProbes(m)
    if nodAndShuffle then allowed.filter(_ === GuideProbe.GmosOIWFS) else allowed

  def isProbeAllowed(
    observingMode: ObservingModeType,
    probe:         GuideProbe,
    altair:        Option[AltairMode] = None,
    nodAndShuffle: Boolean = false
  ): Boolean =
    probe match
      // A mode that guides may also go unguided by choice, but never behind Altair.
      case GuideProbe.Unguided => altair.isEmpty && allowedProbes(observingMode).nonEmpty
      case p                   => allowedProbes(observingMode, altair, nodAndShuffle).contains(p)

  // Split out so the compiler enforces exhaustivity: adding a facility mode
  // must not silently fall through to a MatchError at runtime.
  private def facilityProbes(observingMode: FacilityObservingModeType): SortedSet[GuideProbe] =
    observingMode match
      case FacilityObservingModeType.GmosNorthLongSlit | FacilityObservingModeType.GmosSouthLongSlit |
           FacilityObservingModeType.GmosNorthImaging  | FacilityObservingModeType.GmosSouthImaging  |
           FacilityObservingModeType.GmosNorthMos      | FacilityObservingModeType.GmosSouthMos      |
           FacilityObservingModeType.GmosNorthIfu      | FacilityObservingModeType.GmosSouthIfu      =>
        Pwfs + GuideProbe.GmosOIWFS
      case FacilityObservingModeType.Flamingos2LongSlit | FacilityObservingModeType.Flamingos2Imaging |
           FacilityObservingModeType.Flamingos2Mos =>
        Pwfs + GuideProbe.Flamingos2OIWFS
      case FacilityObservingModeType.Igrins2LongSlit =>
        Pwfs
      case FacilityObservingModeType.GnirsImaging | FacilityObservingModeType.GnirsLongSlit |
           FacilityObservingModeType.GnirsIfu =>
        Pwfs
      case FacilityObservingModeType.GhostIfu =>
        Pwfs
      case FacilityObservingModeType.ScorpioLongSlit | FacilityObservingModeType.ScorpioImaging =>
        Pwfs

  /**
   * The probe AGS selects by default: the most preferred allowed probe.  An
   * OIWFS cannot track a nonsidereal target, so it drops out of the running;
   * the Altair WFS itself can track a nonsidereal star.
   */
  def defaultGuideProbe(
    observingMode: ObservingModeType,
    trackType:     TrackType,
    altair:        Option[AltairMode] = None,
    nodAndShuffle: Boolean = false
  ): Option[GuideProbe] =
    allowedProbes(observingMode, altair, nodAndShuffle)
      .filter:
        case GuideProbe.GmosOIWFS | GuideProbe.Flamingos2OIWFS => trackType === TrackType.Sidereal
        case _                                                 => true
      .headOption

object probes extends probes
