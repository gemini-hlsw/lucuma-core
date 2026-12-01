// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.enums

import io.circe.testing.CodecTests
import io.circe.testing.instances.arbitraryJson
import lucuma.core.util.Enumerated
import lucuma.core.util.arb.ArbEnumerated.given
import lucuma.core.util.laws.EnumeratedTests
import monocle.law.discipline.PrismTests
import munit.*

import scala.reflect.ClassTag

enum Theme(val tag: String) derives Enumerated:
   case Light extends Theme("light")
   case Dark extends Theme("dark")

enum Shade(val tag: String) derives Enumerated:
   case Light extends Shade("light")
   case Sepia extends Shade("sepia") with Enumerated.Obsolete
   case Mauve extends Shade("mauve") with Enumerated.Obsolete("Out of fashion.")
   case Dark extends Shade("dark")

class EnumeratedSuite extends DisciplineSuite {

  def checkEnumLaws[A: Enumerated](implicit ct: ClassTag[A]) = {
    val className = ct.runtimeClass.getSimpleName
    checkAll(s"Enumerated[$className]", EnumeratedTests[A].enumerated)
    checkAll(s"Prism[String, $className]", PrismTests(Enumerated.fromTag[A]))
    checkAll(s"Codec[$className]", CodecTests[A].unserializableCodec)
  }

  // Check some Enumerateds
  checkEnumLaws[Site]
  checkEnumLaws[TwilightType]
  checkEnumLaws[EventType]
  checkEnumLaws[SchedulingMode]
  checkEnumLaws[GroupStatus]
  checkEnumLaws[GroupConstraintViolationCode]
  checkEnumLaws[GroupStandingStatus]

  // Derivation
  checkEnumLaws[Theme]
  checkEnumLaws[Shade]

  test("Derived members") {
    val derived = Enumerated[Theme]
    val built = Enumerated.from(Theme.Light, Theme.Dark).withTag(_.tag)

    assertEquals(derived.all, built.all)
    assertEquals(derived.all.map(_.tag), built.all.map(_.tag))
    assertEquals(derived.all.map(_.tag).map(derived.fromTag), built.all.map(_.tag).map(built.fromTag))
  }

  test("Derived obsolete") {
    val derived: Enumerated[Shade] = Enumerated[Shade]

    assertEquals(derived.all, List(Shade.Light, Shade.Sepia, Shade.Mauve, Shade.Dark))
    assertEquals(derived.all.filter(derived.isObsolete), List(Shade.Sepia, Shade.Mauve))
    assertEquals(
      derived.all.map(derived.obsoleteReason),
      List(None, None, Some("Out of fashion."), None)
    )
    assertEquals(derived.allSelectable, List(Shade.Light, Shade.Dark))
  }

  test("Obsolete values still decode") {
    val derived: Enumerated[Shade] = Enumerated[Shade]

    assertEquals(derived.fromTag("sepia"), Some(Shade.Sepia))
    assertEquals(derived.decodeJson(derived(Shade.Sepia)), Right(Shade.Sepia))
  }

  test("Nothing is obsolete without a marked member") {
    val derived: Enumerated[Theme] = Enumerated[Theme]

    assertEquals(derived.all.filter(derived.isObsolete), Nil)
    assertEquals(derived.allSelectable, derived.all)
  }

  test("Built obsolete") {
    val built: Enumerated[Shade] =
      Enumerated
        .from(Shade.Light, Shade.Sepia, Shade.Dark)
        .withTag(_.tag, Set(Shade.Sepia).contains, _ => Some("Faded."))

    assertEquals(built.allSelectable, List(Shade.Light, Shade.Dark))
    assertEquals(built.obsoleteReason(Shade.Sepia), Some("Faded."))
  }

  test("Obsolete Gpi members") {
    val instance: Enumerated[GpiApodizer] = Enumerated[GpiApodizer]

    assertEquals(instance.all.filter(instance.isObsolete), List(GpiApodizer.APOD_STAR))
    assertEquals(
      Enumerated[GpiObservingMode].all.filter(Enumerated[GpiObservingMode].isObsolete),
      List(GpiObservingMode.H_STAR)
    )
  }

  test("Gpi observing modes resolve their H mode") {
    assertEquals(
      GpiObservingMode.CORON_Y_BAND.correspondingHMode.value,
      GpiObservingMode.CORON_H_BAND
    )
  }

  test("GMOS IFU acquisition stamp ROI is obsolete") {
    assertEquals(
      Enumerated[GmosIfuAcquisitionRoi].allSelectable,
      List(GmosIfuAcquisitionRoi.Ccd2FullFrame, GmosIfuAcquisitionRoi.FullFrame)
    )
  }

  test("GMOS IFU acquisition stamp ROI says why it is obsolete") {
    assert(
      Enumerated[GmosIfuAcquisitionRoi]
        .obsoleteReason(GmosIfuAcquisitionRoi.StampFullFrame)
        .exists(_.contains("off-axis"))
    )
  }
}
