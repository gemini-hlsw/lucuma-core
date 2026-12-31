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
  checkEnumLaws[GroupNightsType]
  checkEnumLaws[GroupTimingType]
  checkEnumLaws[GroupStandingStatus]
  checkEnumLaws[TelescopeConfigGeneratorType]
  checkEnumLaws[FixedGridShape]
  checkEnumLaws[RandomOffsetShape]

  checkEnumLaws[GnirsFieldShape]
  checkEnumLaws[GnirsImagingOffsetPreset]
  checkEnumLaws[Flamingos2ImagingOffsetPreset]

  // Derivation
  checkEnumLaws[Theme]

  test("Derived members") {
    val derived = Enumerated[Theme]
    val built = Enumerated.from(Theme.Light, Theme.Dark).withTag(_.tag)

    assertEquals(derived.all, built.all)
    assertEquals(derived.all.map(_.tag), built.all.map(_.tag))
    assertEquals(derived.all.map(_.tag).map(derived.fromTag), built.all.map(_.tag).map(built.fromTag))
  }
}
