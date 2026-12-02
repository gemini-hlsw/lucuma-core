// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.enums

import lucuma.core.math.Angle
import lucuma.core.model.PosAngleConstraint
import lucuma.core.util.Enumerated
import monocle.Prism
import monocle.macros.GenPrism

sealed trait ObservingModeType derives Enumerated:
  def tag: String
  def defaultPosAngleConstraint: PosAngleConstraint
  def observatory: Observatory

  def fold[A](
    fd: DaytimeCalibrationObservingModeType => A,
    fe: ExchangeObservingModeType           => A,
    ff: FacilityObservingModeType           => A,
    fv: VisitorObservingModeType            => A
  ): A =
    this match
      case m: DaytimeCalibrationObservingModeType => fd(m)
      case m: ExchangeObservingModeType           => fe(m)
      case m: FacilityObservingModeType           => ff(m)
      case m: VisitorObservingModeType            => fv(m)

  def isDaytimeCalibration: Boolean =
    fold(_ => true, _ => false, _ => false, _ => false)

  def isExchange: Boolean =
    fold(_ => false, _ => true, _ => false, _ => false)

  def isFacility: Boolean =
    fold(_ => false, _ => false, _ => true, _ => false)

  def isVisitor: Boolean =
    fold(_ => false, _ => false, _ => false, _ => true)

  def isMos: Boolean = false

  // Only facility instruments can sit behind Altair.
  def supportsAltair: Boolean =
    fold(_ => false, _ => false, _.instrument.supportsAltair, _ => false)

object ObservingModeType:
  export FacilityObservingModeType.{ values => _, * }
  export VisitorObservingModeType.{ values => _, * }
  export ExchangeObservingModeType.{ values => _, * }
  export DaytimeCalibrationObservingModeType.{ values => _, * }
  val values =
    FacilityObservingModeType.values ++ VisitorObservingModeType.values ++ ExchangeObservingModeType.values ++
      DaytimeCalibrationObservingModeType.values

  val toDaytimeCalibration: Prism[ObservingModeType, DaytimeCalibrationObservingModeType] =
    GenPrism[ObservingModeType, DaytimeCalibrationObservingModeType]

  val toExchange: Prism[ObservingModeType, ExchangeObservingModeType] =
    GenPrism[ObservingModeType, ExchangeObservingModeType]

  val toFacility: Prism[ObservingModeType, FacilityObservingModeType] =
    GenPrism[ObservingModeType, FacilityObservingModeType]

  val toVisitor: Prism[ObservingModeType, VisitorObservingModeType] =
    GenPrism[ObservingModeType, VisitorObservingModeType]

// Exchange observing modes: a Gemini PI requesting time at another observatory
// (Keck or Subaru) via an exchange.  The mode tag encodes the observatory; the
// specific exchange instrument is carried alongside in the observation's config.
// These are not Gemini instruments and are not supported by ITC or AGS, so they
// have no `Instrument`.
enum ExchangeObservingModeType(
  val tag: String,
  val observatory: Observatory
) extends ObservingModeType derives Enumerated:
  val defaultPosAngleConstraint = PosAngleConstraint.Fixed(Angle.Angle0) // for all exchanges
  case ExchangeKeck   extends ExchangeObservingModeType("exchange_keck",   Observatory.Keck)
  case ExchangeSubaru extends ExchangeObservingModeType("exchange_subaru", Observatory.Subaru)

// Daytime calibration observing modes: staff-created calibrations taken without a
// science target.  The instrument is carried alongside in the observation's config.
enum DaytimeCalibrationObservingModeType(
  val tag: String
) extends ObservingModeType derives Enumerated:
  val defaultPosAngleConstraint = PosAngleConstraint.Fixed(Angle.Angle0)
  case DaytimeCalibration extends DaytimeCalibrationObservingModeType("daytime_calibration")

  override def observatory: Observatory =
    Observatory.Gemini

  val daytimeCalInstruments: Set[Instrument] =
    Set(
      Instrument.Flamingos2,
      Instrument.Ghost,
      Instrument.GmosNorth,
      Instrument.GmosSouth,
      Instrument.Gnirs,
      Instrument.Igrins2
    )

enum FacilityObservingModeType(
  val tag: String,
  val instrument: Instrument,
  val defaultPosAngleConstraint: PosAngleConstraint
) extends ObservingModeType derives Enumerated:
  case Flamingos2Imaging  extends FacilityObservingModeType("flamingos_2_imaging",   Instrument.Flamingos2, PosAngleConstraint.Unbounded)
  case Flamingos2LongSlit extends FacilityObservingModeType("flamingos_2_long_slit", Instrument.Flamingos2, PosAngleConstraint.AverageParallactic)
  case Flamingos2Mos      extends FacilityObservingModeType("flamingos_2_mos",       Instrument.Flamingos2, PosAngleConstraint.Fixed(Angle.Angle0))
  case GhostIfu           extends FacilityObservingModeType("ghost_ifu",             Instrument.Ghost,      PosAngleConstraint.Fixed(Angle.Angle0))
  case GmosNorthImaging   extends FacilityObservingModeType("gmos_north_imaging",    Instrument.GmosNorth,  PosAngleConstraint.Unbounded)
  case GmosNorthLongSlit  extends FacilityObservingModeType("gmos_north_long_slit",  Instrument.GmosNorth,  PosAngleConstraint.AverageParallactic)
  case GmosNorthIfu       extends FacilityObservingModeType("gmos_north_ifu",        Instrument.GmosNorth,  PosAngleConstraint.Fixed(Angle.Angle0))
  case GmosNorthMos       extends FacilityObservingModeType("gmos_north_mos",        Instrument.GmosNorth,  PosAngleConstraint.Fixed(Angle.Angle0))
  case GmosSouthImaging   extends FacilityObservingModeType("gmos_south_imaging",    Instrument.GmosSouth,  PosAngleConstraint.Unbounded)
  case GmosSouthLongSlit  extends FacilityObservingModeType("gmos_south_long_slit",  Instrument.GmosSouth,  PosAngleConstraint.AverageParallactic)
  case GmosSouthIfu       extends FacilityObservingModeType("gmos_south_ifu",        Instrument.GmosSouth,  PosAngleConstraint.Fixed(Angle.Angle0))
  case GmosSouthMos       extends FacilityObservingModeType("gmos_south_mos",        Instrument.GmosSouth,  PosAngleConstraint.Fixed(Angle.Angle0))
  case GnirsImaging       extends FacilityObservingModeType("gnirs_imaging",         Instrument.Gnirs,      PosAngleConstraint.Unbounded)
  case GnirsLongSlit      extends FacilityObservingModeType("gnirs_long_slit",       Instrument.Gnirs,      PosAngleConstraint.AverageParallactic)
  case GnirsIfu           extends FacilityObservingModeType("gnirs_ifu",             Instrument.Gnirs,      PosAngleConstraint.Fixed(Angle.Angle0))
  case Igrins2LongSlit    extends FacilityObservingModeType("igrins_2_long_slit",    Instrument.Igrins2,    PosAngleConstraint.AverageParallactic)
  case ScorpioLongSlit    extends FacilityObservingModeType("scorpio_long_slit",     Instrument.Scorpio,    PosAngleConstraint.AverageParallactic)
  case ScorpioImaging     extends FacilityObservingModeType("scorpio_imaging",       Instrument.Scorpio,    PosAngleConstraint.Unbounded)

  override def observatory: Observatory =
    Observatory.Gemini

  override def isMos: Boolean =
    this match
      case Flamingos2Mos | GmosNorthMos | GmosSouthMos => true
      case _                                           => false

enum VisitorObservingModeType(
  val tag: String,
  val instrument: Instrument
) extends ObservingModeType derives Enumerated:
  val defaultPosAngleConstraint = PosAngleConstraint.Fixed(Angle.Angle0) // for all visitors
  case AlopekeSpeckle     extends VisitorObservingModeType("alopeke_speckle",        Instrument.Alopeke)
  case AlopekeWideField   extends VisitorObservingModeType("alopeke_wide_field",     Instrument.Alopeke)
  case VisitorNorth       extends VisitorObservingModeType("visitor_north",          Instrument.VisitorNorth)
  case VisitorSouth       extends VisitorObservingModeType("visitor_south",          Instrument.VisitorSouth)
  case MaroonX            extends VisitorObservingModeType("maroon_x",               Instrument.MaroonX)
  case ZorroSpeckle       extends VisitorObservingModeType("zorro_speckle",          Instrument.Zorro)
  case ZorroWideField     extends VisitorObservingModeType("zorro_wide_field",       Instrument.Zorro)

  override def observatory: Observatory =
    Observatory.Gemini
