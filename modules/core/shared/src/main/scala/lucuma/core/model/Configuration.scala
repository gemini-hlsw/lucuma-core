// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model

import cats.Eq
import cats.derived.*
import cats.kernel.Order
import cats.syntax.all.*
import lucuma.core.enums.AltairMode
import lucuma.core.enums.Flamingos2Disperser
import lucuma.core.enums.Flamingos2Filter
import lucuma.core.enums.Flamingos2LyotWheel
import lucuma.core.enums.GhostResolutionMode
import lucuma.core.enums.GmosNorthFilter
import lucuma.core.enums.GmosNorthGrating
import lucuma.core.enums.GmosNorthIfuFpu
import lucuma.core.enums.GmosSouthFilter
import lucuma.core.enums.GmosSouthGrating
import lucuma.core.enums.GmosSouthIfuFpu
import lucuma.core.enums.GnirsCamera
import lucuma.core.enums.GnirsFieldShape
import lucuma.core.enums.GnirsFilter
import lucuma.core.enums.GnirsFpuIfu
import lucuma.core.enums.GnirsGrating
import lucuma.core.enums.GnirsPrism
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.SchedulingMode
import lucuma.core.enums.ScorpioFilter
import lucuma.core.enums.ScorpioFpu
import lucuma.core.enums.SkyBackground
import lucuma.core.enums.VisitorObservingModeType
import lucuma.core.enums.WaterVapor
import lucuma.core.geom.*
import lucuma.core.geom.gnirs
import lucuma.core.geom.jts.interpreter.given
import lucuma.core.math.Angle
import lucuma.core.math.Coordinates
import lucuma.core.math.Offset
import lucuma.core.math.Region
import lucuma.core.model.Configuration.ObservingMode.*
import lucuma.core.model.sequence.flamingos2.Flamingos2FpuMask

/**
 * What staff approve about an observation: the conditions it needs, where it
 * points, how it observes, and what the Scheduler may do to it.
 *
 * The scheduling mode is part of the configuration because every rung above
 * `Unconstrained` constrains the Scheduler, so it is approved per configuration:
 * a program gets `Uninterruptible` for the observations that need it, and only
 * those.  The Target of Opportunity activation is deliberately *not* here.  It is
 * approved program-wide, as a ceiling on the proposal, rather than per
 * configuration.
 */
case class Configuration(
  conditions:     Configuration.Conditions,
  target:         Either[Coordinates, Region],
  observingMode:  Configuration.ObservingMode,
  altair:         Option[AltairMode],
  schedulingMode: SchedulingMode
) derives Eq:
  def subsumes(other: Configuration): Boolean =
    conditions >= other.conditions &&
    altair === other.altair &&
    // A ladder: each rung keeps every restriction below it, so approval of a
    // stricter mode covers the looser ones.
    schedulingMode >= other.schedulingMode &&
    observingMode.subsumes(other.observingMode) && {
    (target, other.target) match
      case (Left(self), Left(other))   => observingMode.radius.toDoubleDegrees >= self.angularDistance(other).toDoubleDegrees
      case (Left(self), Right(other))  => false // coords never subsume region
      case (Right(self), Left(other))  => self.contains(other) // region contains coords
      case (Right(self), Right(other)) => self.containsAll(other) // region contains smaller region
    }

object Configuration:

  case class Conditions(
    cloudExtinction: CloudExtinction.Preset,
    imageQuality: ImageQuality.Preset,
    skyBackground: SkyBackground,
    waterVapor: WaterVapor,
  )

  object Conditions:

    given Order[Conditions] =
      Order.reverse: // larger means better here
        Order.by: conds =>
          (conds.cloudExtinction, conds.imageQuality, conds.skyBackground, conds.waterVapor)

  // The radius is used to allow the user to move the base position around without needing approval.
  // We limit this to the radius of the FOV, so you can move the base position anywhere that would be visible from the approved position.
  sealed abstract class ObservingMode(val tpe: ObservingModeType, val radius: Angle):
    def flamingos2Imaging:  Option[Flamingos2Imaging   ] = Some(this).collect { case m: Flamingos2Imaging    => m }
    def flamingos2LongSlit: Option[Flamingos2LongSlit  ] = Some(this).collect { case m: Flamingos2LongSlit   => m }
    def flamingos2Mos:      Option[Flamingos2Mos       ] = Some(this).collect { case m: Flamingos2Mos        => m }
    def ghostIfu:           Option[GhostIfu            ] = Some(this).collect { case m: GhostIfu             => m }
    def gmosNorthIfu:       Option[GmosNorthIfu        ] = Some(this).collect { case m: GmosNorthIfu         => m }
    def gmosNorthImaging:   Option[GmosNorthImaging    ] = Some(this).collect { case m: GmosNorthImaging     => m }
    def gmosNorthLongSlit:  Option[GmosNorthLongSlit   ] = Some(this).collect { case m: GmosNorthLongSlit    => m }
    def gmosNorthMos:       Option[GmosNorthMos        ] = Some(this).collect { case m: GmosNorthMos         => m }
    def gmosSouthIfu:       Option[GmosSouthIfu        ] = Some(this).collect { case m: GmosSouthIfu         => m }
    def gmosSouthImaging:   Option[GmosSouthImaging    ] = Some(this).collect { case m: GmosSouthImaging     => m }
    def gmosSouthLongSlit:  Option[GmosSouthLongSlit   ] = Some(this).collect { case m: GmosSouthLongSlit    => m }
    def gmosSouthMos:       Option[GmosSouthMos        ] = Some(this).collect { case m: GmosSouthMos         => m }
    def gnirsLongSlit:      Option[GnirsLongSlit       ] = Some(this).collect { case m: GnirsLongSlit        => m }
    def gnirsIfu:           Option[GnirsIfu            ] = Some(this).collect { case m: GnirsIfu             => m }
    def gnirsImaging:       Option[GnirsImaging        ] = Some(this).collect { case m: GnirsImaging         => m }
    def igrins2LongSlit:    Option[Igrins2LongSlit.type] = Some(this).collect { case m: Igrins2LongSlit.type => m }
    def scorpioImaging:     Option[ScorpioImaging      ] = Some(this).collect { case m: ScorpioImaging       => m }
    def scorpioLongSlit:    Option[ScorpioLongSlit     ] = Some(this).collect { case m: ScorpioLongSlit      => m }
    def visitor:            Option[Visitor]              = Some(this).collect { case m: Visitor              => m }

    def subsumes(other: ObservingMode): Boolean =
      (this, other) match
        case (Flamingos2LongSlit(d1),    Flamingos2LongSlit(d2)) => d1 === d2
        case (Flamingos2Mos(d1),         Flamingos2Mos(d2))      => d1 === d2
        case (GhostIfu(r1),              GhostIfu(r2))           => r1 === r2

        case (GmosNorthLongSlit(g1, n1), GmosNorthLongSlit(g2, n2)) => g1 === g2 && n1 === n2
        case (GmosNorthMos(g1, n1),      GmosNorthMos(g2, n2))      => g1 === g2 && n1 === n2
        case (GmosSouthLongSlit(g1, n1), GmosSouthLongSlit(g2, n2)) => g1 === g2 && n1 === n2
        case (GmosSouthMos(g1, n1),      GmosSouthMos(g2, n2))      => g1 === g2 && n1 === n2

        // The focal plane unit is part of the configuration because it decides the field
        // and, with two slits, how much of the spectrum the blocking filter leaves.
        case (GmosNorthIfu(g1, u1),      GmosNorthIfu(g2, u2))   => g1 === g2 && u1 === u2
        case (GmosSouthIfu(g1, u1),      GmosSouthIfu(g2, u2))   => g1 === g2 && u1 === u2

        // An approved imaging configuration covers any subset of its filters: dropping a filter needs
        // no new approval, adding one does.  This reinstates the check relaxed in sc-8036 (sc-9766).
        case (GmosNorthImaging(f1),      GmosNorthImaging(f2))      => f2.forall(f1.contains)
        case (GmosSouthImaging(f1),      GmosSouthImaging(f2))      => f2.forall(f1.contains)
        case (Flamingos2Imaging(f1),     Flamingos2Imaging(f2))     => f2.forall(f1.contains)
        case (GnirsImaging(c1, f1),      GnirsImaging(c2, f2))      => c1 === c2 && f2.forall(f1.contains)
        case (ScorpioImaging(f1),        ScorpioImaging(f2))        => f2.forall(f1.contains)

        case (Igrins2LongSlit,           Igrins2LongSlit)           => true
        case (GnirsLongSlit(g1, c1, p1), GnirsLongSlit(g2, c2, p2)) => g1 === g2 && c1 === c2 && p1 === p2
        case (GnirsIfu(g1, f1),          GnirsIfu(g2, f2))          => g1 === g2 && f1 === f2
        case (ScorpioLongSlit(f1),       ScorpioLongSlit(f2))       => f1 === f2
        case (Visitor(ma, ra),           Visitor(mb, rb))           => ma === mb && rb.toMicroarcseconds <= ra.toMicroarcseconds
        case _                                                      => false

  object ObservingMode:

    object Radii:
      // The same expression as the long slit below, which is already the full imaging field: the
      // slit does not narrow how far the base may move along it.  Named separately so the two
      // can diverge without one silently changing the other.
      val Flamingos2Imaging  = flamingos2.scienceArea.shapeAt(Angle.Angle0, Offset.Zero, Flamingos2LyotWheel.F16, Flamingos2FpuMask.Imaging).eval.radius
      val Flamingos2LongSlit = flamingos2.scienceArea.shapeAt(Angle.Angle0, Offset.Zero, Flamingos2LyotWheel.F16, Flamingos2FpuMask.Imaging).eval.radius
      val Flamingos2Mos      = flamingos2.scienceArea.mosMode.shapeAt(Angle.Angle0, Offset.Zero).eval.radius
      val GhostIfu           = ghost.scienceArea.fov.eval.radius
      val GmosLongSlit       = gmos.scienceArea.longSlitFov(Angle.fromMicroarcseconds(2L)).eval.radius // width doesn't matter but should be > 1 µas
      val GmosImaging        = gmos.scienceArea.imaging.eval.radius
      val GmosMos            = gmos.scienceArea.imaging.eval.radius.bisect // We allow moving up to half of the imaging field
      val GnirsImagingRound  = gnirs.scienceArea.roundImagingFov.eval.radius // the smallest GNIRS imaging field, and camera-independent
      val Igrins2LongSlit    = igrins2.scienceArea.scienceSlitFOV.eval.radius
      val ScorpioImaging     = scorpio.scienceArea.imagingFov.eval.radius
      val ScorpioLongSlit    = scorpio.scienceArea.longSlitFov(Angle.fromMicroarcseconds(2L)).eval.radius // width doesn't matter but should be > 1 µas

      private val GnirsImagingKeyhole: Map[GnirsCamera, Angle] =
        GnirsCamera.values.toList.fproduct(c => gnirs.scienceArea.keyholeImagingFov(c).eval.radius).toMap

      // The field every one of the filters sees, so that a base moved anywhere within it stays
      // on the detector whichever approved filter is used.  The Y, J and K MK filters see the
      // small round field and the rest the camera-dependent keyhole, so the keyhole applies only
      // when no MK filter is among them.  With no filters at all, the smallest: the round field.
      def gnirsImaging(camera: GnirsCamera, filters: List[GnirsFilter]): Angle =
        if filters.nonEmpty && filters.forall(_.fieldShape === GnirsFieldShape.Keyhole) then GnirsImagingKeyhole(camera)
        else GnirsImagingRound

      def gmosIfu(fieldWidth: Angle): Angle =
        gmos.scienceArea.ifuFov(fieldWidth).eval.radius

      def gnirsLongSlit(camera: GnirsCamera, prism: GnirsPrism): Angle =
        gnirs.all.slitLength(camera, prism).bisect

      // The IFU science-area height depends on the resolution.
      def gnirsIfu(fpu: GnirsFpuIfu): Angle =
        val height: Angle = fpu match
          case GnirsFpuIfu.LowResolution  => gnirs.IfuLowResHeight
          case GnirsFpuIfu.HighResolution => gnirs.IfuHighResHeight
        height.bisect

    case class Flamingos2Imaging(filters: List[Flamingos2Filter]) extends ObservingMode(ObservingModeType.Flamingos2Imaging, Radii.Flamingos2Imaging)
    case class Flamingos2LongSlit(disperser: Flamingos2Disperser) extends ObservingMode(ObservingModeType.Flamingos2LongSlit, Radii.Flamingos2LongSlit)
    case class Flamingos2Mos(disperser: Flamingos2Disperser) extends ObservingMode(ObservingModeType.Flamingos2Mos, Radii.Flamingos2Mos)
    case class GhostIfu(resolutionMode: GhostResolutionMode) extends ObservingMode(ObservingModeType.GhostIfu, Radii.GhostIfu)
    case class GmosNorthIfu(grating: GmosNorthGrating, fpu: GmosNorthIfuFpu) extends ObservingMode(ObservingModeType.GmosNorthIfu, Radii.gmosIfu(fpu.fieldWidth))
    case class GmosNorthImaging(filters: List[GmosNorthFilter]) extends ObservingMode(ObservingModeType.GmosNorthImaging, Radii.GmosImaging)
    case class GmosNorthLongSlit(grating: GmosNorthGrating, isNodAndShuffle: Boolean) extends ObservingMode(ObservingModeType.GmosNorthLongSlit, Radii.GmosLongSlit)
    case class GmosNorthMos(grating: GmosNorthGrating, isNodAndShuffle: Boolean) extends ObservingMode(ObservingModeType.GmosNorthMos, Radii.GmosMos)
    case class GmosSouthIfu(grating: GmosSouthGrating, fpu: GmosSouthIfuFpu) extends ObservingMode(ObservingModeType.GmosSouthIfu, Radii.gmosIfu(fpu.fieldWidth))
    case class GmosSouthImaging(filters: List[GmosSouthFilter]) extends ObservingMode(ObservingModeType.GmosSouthImaging, Radii.GmosImaging)
    case class GmosSouthLongSlit(grating: GmosSouthGrating, isNodAndShuffle: Boolean) extends ObservingMode(ObservingModeType.GmosSouthLongSlit, Radii.GmosLongSlit)
    case class GmosSouthMos(grating: GmosSouthGrating, isNodAndShuffle: Boolean) extends ObservingMode(ObservingModeType.GmosSouthMos, Radii.GmosMos)
    case class GnirsLongSlit(grating: GnirsGrating, camera: GnirsCamera, prism: GnirsPrism) extends ObservingMode(ObservingModeType.GnirsLongSlit, Radii.gnirsLongSlit(camera, prism))
    case class GnirsIfu(grating: GnirsGrating, fpu: GnirsFpuIfu) extends ObservingMode(ObservingModeType.GnirsIfu, Radii.gnirsIfu(fpu))
    case class GnirsImaging(camera: GnirsCamera, filters: List[GnirsFilter]) extends ObservingMode(ObservingModeType.GnirsImaging, Radii.gnirsImaging(camera, filters))
    case object Igrins2LongSlit extends ObservingMode(ObservingModeType.Igrins2LongSlit, Radii.Igrins2LongSlit)
    case class ScorpioImaging(filters: List[ScorpioFilter]) extends ObservingMode(ObservingModeType.ScorpioImaging, Radii.ScorpioImaging)
    case class ScorpioLongSlit(fpu: ScorpioFpu) extends ObservingMode(ObservingModeType.ScorpioLongSlit, Radii.ScorpioLongSlit)
    case class Visitor(mode: VisitorObservingModeType, override val radius: Angle) extends ObservingMode(mode, radius)
