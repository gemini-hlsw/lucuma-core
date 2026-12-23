// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model

import cats.syntax.all.*
import lucuma.core.enums.AltairMode
import lucuma.core.enums.FacilityObservingModeType
import lucuma.core.enums.GnirsCamera
import lucuma.core.enums.GnirsFieldShape
import lucuma.core.enums.GnirsFilter
import lucuma.core.enums.GnirsPrism
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.SchedulingMode
import lucuma.core.enums.VisitorObservingModeType
import lucuma.core.geom.gnirs
import lucuma.core.geom.jts.interpreter.given
import lucuma.core.model.arb.ArbConfiguration.given
import lucuma.core.util.arb.ArbEnumerated.given
import munit.ScalaCheckSuite
import org.scalacheck.*
import org.scalacheck.Prop.*
import org.scalacheck.rng.Seed

import scala.compiletime.constValueTuple
import scala.compiletime.summonAll
import scala.deriving.Mirror

final class ConfigurationSuite extends ScalaCheckSuite:
  import Configuration.ObservingMode.*
  import Configuration.ObservingMode.Radii

  // Guards against adding an ObservingModeType without a Configuration.ObservingMode for it.  The
  // subclasses come from the compiler-derived Mirror, so there is no list here to keep up to date;
  // a new subclass without an Arbitrary given fails to compile.  Exchange and daytime calibration modes
  // are deliberately excluded: neither is a Gemini science configuration needing approval.
  test("every facility and visitor ObservingModeType has exactly one Configuration.ObservingMode"):
    val m      = summon[Mirror.SumOf[Configuration.ObservingMode]]
    val labels = constValueTuple[m.MirroredElemLabels].toList.asInstanceOf[List[String]]
    val arbs   = summonAll[Tuple.Map[m.MirroredElemTypes, Arbitrary]].toList.asInstanceOf[List[Arbitrary[Configuration.ObservingMode]]]

    // Enough samples, with a fixed seed, to reach every mode a subclass can produce (e.g. Visitor).
    val produced: Map[ObservingModeType, Set[String]] =
      labels.zip(arbs).flatMap { (label, arb) =>
        Gen.listOfN(500, arb.arbitrary)(Gen.Parameters.default, Seed(0L)).orEmpty.map(_.tpe -> label)
      }.groupMap(_._1)(_._2).view.mapValues(_.toSet).toMap

    val expected: Set[ObservingModeType] =
      (FacilityObservingModeType.values ++ VisitorObservingModeType.values).toSet

    val missing    = (expected -- produced.keySet).toList.map(t => s"No Configuration.ObservingMode for ${t.tag}")
    val unexpected = (produced.keySet -- expected).toList.map(t => s"Unexpected Configuration.ObservingMode for ${t.tag}")
    val duplicated = produced.toList.collect:
      case (t, ls) if ls.sizeIs > 1 => s"More than one Configuration.ObservingMode for ${t.tag}: ${ls.toList.sorted.mkString(", ")}"

    val problems = missing ++ unexpected ++ duplicated
    assert(problems.isEmpty, problems.mkString("\n"))

  test("Flamingos2 Imaging covers a subset of its filters, not an addition"):
    forAll: (cfg: Configuration, a: Flamingos2Imaging, b: Flamingos2Imaging) =>
      val ca = cfg.copy(observingMode = a)
      val cb = cfg.copy(observingMode = b)
      assertEquals(ca.subsumes(cb), b.filters.forall(a.filters.contains))
      assertEquals(cb.subsumes(ca), a.filters.forall(b.filters.contains))

  test("Flamingos2 Imaging covers its own filters minus one"):
    forAll: (cfg: Configuration, a: Flamingos2Imaging) =>
      val c = cfg.copy(observingMode = a)
      assert(c.subsumes(cfg.copy(observingMode = a.copy(filters = a.filters.drop(1)))))

  test("GNIRS Imaging covers a subset of its filters, not an addition"):
    forAll: (cfg: Configuration, a: GnirsImaging, b: GnirsImaging) =>
      val ca = cfg.copy(observingMode = a)
      val cb = cfg.copy(observingMode = b)
      assertEquals(ca.subsumes(cb), a.camera === b.camera && b.filters.forall(a.filters.contains))
      assertEquals(cb.subsumes(ca), a.camera === b.camera && a.filters.forall(b.filters.contains))

  test("GNIRS Imaging is constrained by camera"):
    forAll: (cfg: Configuration, a: GnirsImaging, c: GnirsCamera) =>
      val ca = cfg.copy(observingMode = a)
      val cb = cfg.copy(observingMode = a.copy(camera = c))
      assertEquals(ca.subsumes(cb), a.camera === c)

  test("GNIRS Imaging covers its own filters minus one"):
    forAll: (cfg: Configuration, a: GnirsImaging) =>
      val c = cfg.copy(observingMode = a)
      assert(c.subsumes(cfg.copy(observingMode = a.copy(filters = a.filters.drop(1)))))

  // The approval radius is the field every approved filter sees, so that a base moved anywhere
  // within it stays on the detector whichever is used: the round field the MK filters see,
  // the smallest GNIRS imaging science area, unless all filters see the camera's keyhole.
  // The keyhole is bounded below by half the no-XD slit length.
  test("GNIRS Imaging radius is the round field, smaller than the keyhole"):
    assertEqualsDouble(Radii.GnirsImagingRound.toSignedDoubleDegrees * 3600, 12.816, 0.001)
    forAll: (camera: GnirsCamera) =>
      assert(Radii.GnirsImagingRound.toMicroarcseconds < Radii.gnirsLongSlit(camera, GnirsPrism.Mirror).toMicroarcseconds)

  test("GNIRS Imaging radius is the keyhole only when no filter is an MK one"):
    forAll: (a: GnirsImaging) =>
      val round   = a.filters.isEmpty || a.filters.exists(_.fieldShape === GnirsFieldShape.Circular)
      val keyhole = gnirs.scienceArea.keyholeImagingFov(a.camera).eval.radius
      assertEquals(a.radius, if round then Radii.GnirsImagingRound else keyhole)
      assert(keyhole.toMicroarcseconds >= Radii.gnirsLongSlit(a.camera, GnirsPrism.Mirror).toMicroarcseconds)

  test("GNIRS Imaging radius depends on the camera"):
    val keyholeOnly = List(GnirsFilter.Order3)
    assertNotEquals(
      GnirsImaging(GnirsCamera.ShortBlue, keyholeOnly).radius,
      GnirsImaging(GnirsCamera.LongBlue, keyholeOnly).radius
    )
    assertEquals(GnirsImaging(GnirsCamera.LongBlue, GnirsFilter.J :: keyholeOnly).radius, Radii.GnirsImagingRound)

  test("GMOS North Imaging covers a subset of its filters, not an addition"):
    forAll: (cfg: Configuration, a: GmosNorthImaging, b: GmosNorthImaging) =>
      val ca = cfg.copy(observingMode = a)
      val cb = cfg.copy(observingMode = b)
      assertEquals(ca.subsumes(cb), b.filters.forall(a.filters.contains))
      assertEquals(cb.subsumes(ca), a.filters.forall(b.filters.contains))

  test("GMOS North Imaging covers its own filters minus one"):
    forAll: (cfg: Configuration, a: GmosNorthImaging) =>
      val c = cfg.copy(observingMode = a)
      assert(c.subsumes(cfg.copy(observingMode = a.copy(filters = a.filters.drop(1)))))

  test("GMOS South Imaging covers a subset of its filters, not an addition"):
    forAll: (cfg: Configuration, a: GmosSouthImaging, b: GmosSouthImaging) =>
      val ca = cfg.copy(observingMode = a)
      val cb = cfg.copy(observingMode = b)
      assertEquals(ca.subsumes(cb), b.filters.forall(a.filters.contains))
      assertEquals(cb.subsumes(ca), a.filters.forall(b.filters.contains))

  test("GMOS South Imaging covers its own filters minus one"):
    forAll: (cfg: Configuration, a: GmosSouthImaging) =>
      val c = cfg.copy(observingMode = a)
      assert(c.subsumes(cfg.copy(observingMode = a.copy(filters = a.filters.drop(1)))))

  test("GMOS-N long slit is constrained by grating and by whether it nods and shuffles"):
    forAll: (cfg: Configuration, a: GmosNorthLongSlit, b: GmosNorthLongSlit) =>
      val ca = cfg.copy(observingMode = a)
      val cb = cfg.copy(observingMode = b)
      val same = a.grating === b.grating && a.isNodAndShuffle === b.isNodAndShuffle
      assertEquals(ca.subsumes(cb), same)
      assertEquals(cb.subsumes(ca), same)

  test("GMOS-S long slit is constrained by grating and by whether it nods and shuffles"):
    forAll: (cfg: Configuration, a: GmosSouthLongSlit, b: GmosSouthLongSlit) =>
      val ca = cfg.copy(observingMode = a)
      val cb = cfg.copy(observingMode = b)
      val same = a.grating === b.grating && a.isNodAndShuffle === b.isNodAndShuffle
      assertEquals(ca.subsumes(cb), same)
      assertEquals(cb.subsumes(ca), same)

  test("GMOS-N MOS is constrained by grating and by whether it nods and shuffles"):
    forAll: (cfg: Configuration, a: GmosNorthMos, b: GmosNorthMos) =>
      val ca = cfg.copy(observingMode = a)
      val cb = cfg.copy(observingMode = b)
      val same = a.grating === b.grating && a.isNodAndShuffle === b.isNodAndShuffle
      assertEquals(ca.subsumes(cb), same)
      assertEquals(cb.subsumes(ca), same)

  test("GMOS-S MOS is constrained by grating and by whether it nods and shuffles"):
    forAll: (cfg: Configuration, a: GmosSouthMos, b: GmosSouthMos) =>
      val ca = cfg.copy(observingMode = a)
      val cb = cfg.copy(observingMode = b)
      val same = a.grating === b.grating && a.isNodAndShuffle === b.isNodAndShuffle
      assertEquals(ca.subsumes(cb), same)
      assertEquals(cb.subsumes(ca), same)

  test("Altair mode must match exactly"):
    forAll: (cfg: Configuration, a: Option[AltairMode], b: Option[AltairMode]) =>
      val ca = cfg.copy(altair = a)
      val cb = cfg.copy(altair = b)
      assertEquals(ca.subsumes(cb), a === b)
      assertEquals(cb.subsumes(ca), a === b)

  test("an approved scheduling mode covers itself and every looser rung"):
    forAll: (cfg: Configuration, a: SchedulingMode, b: SchedulingMode) =>
      val ca = cfg.copy(schedulingMode = a)
      val cb = cfg.copy(schedulingMode = b)
      assertEquals(ca.subsumes(cb), cfg.subsumes(cfg) && a >= b)

  test("approval of Uninterruptible covers an Unconstrained observation, not the reverse"):
    forAll: (cfg: Configuration) =>
      val strict = cfg.copy(schedulingMode = SchedulingMode.Uninterruptible)
      val loose  = cfg.copy(schedulingMode = SchedulingMode.Unconstrained)
      assertEquals(strict.subsumes(loose), cfg.subsumes(cfg))
      assert(!loose.subsumes(strict))

  test("Flamingos2 MOS is constrained by disperser"):
    forAll: (cfg: Configuration, a: Flamingos2Mos, b: Flamingos2Mos) =>
      val ca = cfg.copy(observingMode = a)
      val cb = cfg.copy(observingMode = b)
      assertEquals(ca.subsumes(cb), a.disperser === b.disperser)
      assertEquals(cb.subsumes(ca), a.disperser === b.disperser)

  test("SCORPIO Imaging covers a subset of its filters, not an addition"):
    forAll: (cfg: Configuration, a: ScorpioImaging, b: ScorpioImaging) =>
      val ca = cfg.copy(observingMode = a)
      val cb = cfg.copy(observingMode = b)
      assertEquals(ca.subsumes(cb), b.filters.forall(a.filters.contains))
      assertEquals(cb.subsumes(ca), a.filters.forall(b.filters.contains))

  test("SCORPIO long slit is constrained by slit"):
    forAll: (cfg: Configuration, a: ScorpioLongSlit, b: ScorpioLongSlit) =>
      val ca = cfg.copy(observingMode = a)
      val cb = cfg.copy(observingMode = b)
      assertEquals(ca.subsumes(cb), a.fpu === b.fpu)
      assertEquals(cb.subsumes(ca), a.fpu === b.fpu)

  test("GHOST IFU is constrained by resolution mode"):
    forAll: (cfg: Configuration, a: GhostIfu, b: GhostIfu) =>
      val ca = cfg.copy(observingMode = a)
      val cb = cfg.copy(observingMode = b)
      assertEquals(ca.subsumes(cb), a.resolutionMode === b.resolutionMode)
      assertEquals(cb.subsumes(ca), a.resolutionMode === b.resolutionMode)
