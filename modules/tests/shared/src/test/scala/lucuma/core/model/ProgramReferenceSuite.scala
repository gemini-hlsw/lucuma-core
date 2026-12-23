// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model

import cats.kernel.laws.discipline.*
import lucuma.core.model.arb.ArbProgramReference
import lucuma.core.optics.laws.discipline.*
import monocle.law.discipline.PrismTests

final class ProgramReferenceSuite extends munit.DisciplineSuite:

  import ArbProgramReference.given
  import ArbProgramReference.*

  checkAll("ProgramReference", OrderTests[ProgramReference].order)

  import ProgramReference.*
  checkAll("Calibration.fromString", FormatTests(Calibration.fromString).formatWith(calibrationStrings))
  checkAll("Engineering.fromString", FormatTests(Engineering.fromString).formatWith(engineeringStrings))
  checkAll("Example.fromString",     PrismTests(Example.fromString))
  checkAll("Keck.fromString",        FormatTests(Keck.fromString).formatWith(keckStrings))
  checkAll("Library.fromString",     PrismTests(Library.fromString))
  checkAll("Science.fromString",     FormatTests(Science.fromString).formatWith(scienceStrings))
  checkAll("Subaru.fromString",      FormatTests(Subaru.fromString).formatWith(subaruStrings))
  checkAll("System.fromString",      PrismTests(System.fromString))

  checkAll("ProgramReference",       FormatTests(ProgramReference.fromString).formatWith(programReferenceStrings))

  test("hyphenated descriptions"):
    List("SYS-PHOT-GMOS-N", "SYS-PHOT-F2", "SYS-SPECTROPHOTOMETRIC", "SYS-SPECPHOTO").foreach { s =>
      assertEquals(System.fromString.getOption(s).map(_.label), Some(s))
      assertEquals(ProgramReference.fromString.getOption(s).map(_.label), Some(s))
    }
    List("SYS-", "SYS--X", "SYS-X-", "SYS-X--Y", "SYS-X-1").foreach { s =>
      assertEquals(System.fromString.getOption(s), None)
    }
    val lib = "G-LIB-GMOSN-PHOT-STD"
    assertEquals(Library.fromString.getOption(lib).map(_.label), Some(lib))
    val obs = "SYS-PHOT-GMOS-N-0001"
    assertEquals(ObservationReference.fromString.getOption(obs).map(_.programReference.label), Some("SYS-PHOT-GMOS-N"))
