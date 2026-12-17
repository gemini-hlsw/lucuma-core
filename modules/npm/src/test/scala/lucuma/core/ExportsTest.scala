// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core

import scala.scalajs.js

class ExportsTest extends munit.FunSuite {
  test("deg2hms") {
    assertNoDiff(deg2hms(0.0), "00:00:00.000")
    assertNoDiff(deg2hms(15.0), "01:00:00.000")
    assertNoDiff(deg2hms(-15.0), "23:00:00.000")
    assertNoDiff(deg2hms(23.4375), "01:33:45.000")
    // Test rounding
    assertNoDiff(deg2hms(359.999999), "00:00:00.000")
    assertNoDiff(deg2hms(0.000001), "00:00:00.000")
    // Large values
    assertNoDiff(deg2hms(972000000000d), "09:52:03.652")
  }

  test("deg2dms") {
    assertNoDiff(deg2dms(0.0), "+00:00:00.00")
    assertNoDiff(deg2dms(15.0), "+15:00:00.00")
    assertNoDiff(deg2dms(-15.0), "-15:00:00.00")
    assertNoDiff(deg2dms(23.4375), "+23:26:15.00")
    // Test rounding
    assertNoDiff(deg2dms(-0.000001), "+00:00:00.00")
    assertNoDiff(deg2dms(0.000001), "+00:00:00.00")
    // South rounds a tie away from zero, as north does
    assertNoDiff(deg2dms(dms2deg("+17:33:56.395")), "+17:33:56.40")
    assertNoDiff(deg2dms(dms2deg("-17:33:56.395")), "-17:33:56.40")
    // Large values
    assertNoDiff(deg2dms(972000000000d), "+31:59:05.22")
  }

  test("hms2deg") {
    assertEquals(hms2deg("00:00:00.000"), 0.0)
    assertEquals(hms2deg("01:00:00.000"), 15.0)
    assertEquals(hms2deg("23:00:00.000"), 345.0)
    assertEquals(hms2deg("01:33:45.000"), 23.4375)
  }

  test("dms2deg") {
    assertEquals(dms2deg("+00:00:00.00"), 0.0)
    assertEquals(dms2deg("+15:00:00.00"), 15.0)
    assertEquals(dms2deg("+23:26:15.00"), 23.4375)
    // Declinations are in [-90, 90], so negative angles must stay negative
    // rather than being shown as their equivalent positive angle.
    assertEquals(dms2deg("-15:00:00.00"), -15d)
    assertEquals(dms2deg("-38:00:00.00"), -38d)
    assertEquals(dms2deg("-90:00:00.00"), -90d)
    assertEquals(dms2deg("+90:00:00.00"), 90d)
  }

  test("signedArcSeconds") {
    assertEquals(signedArcSeconds(360 * 60 * 60), 0d)
    assertEquals(signedArcSeconds(180 * 60 * 60), -648000d)
    assertEquals(signedArcSeconds(90 * 60 * 60), 324000d)
    assertEquals(signedArcSeconds(-90 * 60 * 60), -324000d)
    assertEquals(signedArcSeconds(270 * 60 * 60), -324000d)
    // String input
    assertEquals(signedArcSeconds("0"), 0d)
    assertEquals(signedArcSeconds("324000"), 324000d)
    assertEquals(signedArcSeconds("-324000"), -324000d)
  }

  test("dateToLocalObservingNight") {
    // At or after 14:00 local time the night belongs to the next calendar day
    assertNoDiff(dateToLocalObservingNight(new js.Date(2025, 0, 15, 20, 0, 0)), "2025-01-16")
    assertNoDiff(dateToLocalObservingNight(new js.Date(2025, 0, 15, 14, 0, 0)), "2025-01-16")
    // Before 14:00 local time the night belongs to the current calendar day
    assertNoDiff(dateToLocalObservingNight(new js.Date(2025, 0, 15, 2, 0, 0)), "2025-01-15")
    assertNoDiff(dateToLocalObservingNight(new js.Date(2025, 0, 15, 13, 59, 59)), "2025-01-15")
  }

  test("observingNightAt changes night at 14:00 site time") {
    // Hawaii is UTC-10 all year, so the night changes at 00:00 UTC
    assertNoDiff(observingNightAt("GN", new js.Date("2026-12-16T23:59:59Z")), "2026-12-16")
    assertNoDiff(observingNightAt("GN", new js.Date("2026-12-17T00:00:00Z")), "2026-12-17")
    // Chile is UTC-3 in summer, so the night changes at 17:00 UTC
    assertNoDiff(observingNightAt("GS", new js.Date("2026-12-16T16:59:59Z")), "2026-12-16")
    assertNoDiff(observingNightAt("GS", new js.Date("2026-12-16T17:00:00Z")), "2026-12-17")
    // Chile is UTC-4 in winter, so the night changes at 18:00 UTC
    assertNoDiff(observingNightAt("GS", new js.Date("2026-07-15T17:59:59Z")), "2026-07-15")
    assertNoDiff(observingNightAt("GS", new js.Date("2026-07-15T18:00:00Z")), "2026-07-16")
  }

  test("observingNightAt rejects invalid input") {
    val date = new js.Date("2026-12-16T20:00:00Z")
    interceptMessage[IllegalArgumentException]("Invalid site: XX")(observingNightAt("XX", date))
    interceptMessage[IllegalArgumentException]("Invalid date"):
      observingNightAt("GN", new js.Date("invalid"))
  }

  test("semesterAt changes semester at 14:00 site time") {
    // Hawaii is UTC-10, so semester B starts at 00:00 UTC on 1 August
    assertEquals(semesterAt("GN", new js.Date("2026-07-31T23:59:59Z")).toOption, Some("2026A"))
    assertEquals(semesterAt("GN", new js.Date("2026-08-01T00:00:00Z")).toOption, Some("2026B"))
    // Chile is UTC-4 in winter, so semester B starts at 18:00 UTC on 31 July
    assertEquals(semesterAt("GS", new js.Date("2026-07-31T17:59:59Z")).toOption, Some("2026A"))
    assertEquals(semesterAt("GS", new js.Date("2026-07-31T18:00:00Z")).toOption, Some("2026B"))
    // January belongs to semester B of the previous year
    assertEquals(semesterAt("GN", new js.Date("2027-01-15T12:00:00Z")).toOption, Some("2026B"))
  }

  test("semesterAt rejects invalid input") {
    interceptMessage[IllegalArgumentException]("Invalid site: XX"):
      semesterAt("XX", new js.Date("2026-12-16T20:00:00Z"))
    interceptMessage[IllegalArgumentException]("Invalid date"):
      semesterAt("GN", new js.Date("invalid"))
  }

  test("programSemester") {
    assertEquals(programSemester("G-2027B-1234-Q").toOption, Some("2027B"))
    assertEquals(programSemester("G-2026A-0001-C").toOption, Some("2026A"))
    assertEquals(programSemester("G-2027B-ENG-GMOSN-01").toOption, Some("2027B"))
    // A proposal reference is not a program reference
    assertEquals(programSemester("G-2027B-0123").toOption, None)
    // Example programs have no semester
    assertEquals(programSemester("G-EXM-GMOSN").toOption, None)
    assertEquals(programSemester("p-172").toOption, None)
    assertEquals(programSemester("").toOption, None)
  }

  test("proposalSemester") {
    assertEquals(proposalSemester("G-2027B-0123").toOption, Some("2027B"))
    assertEquals(proposalSemester("G-2027B-0123-Q").toOption, None)
    assertEquals(proposalSemester("p-110").toOption, None)
  }

  test("formatRa rounds with carry") {
    assertNoDiff(formatRa(hms2deg("01:01:45.034320"), 2), "01:01:45.03")
    assertNoDiff(formatRa(hms2deg("01:01:45.036"), 2), "01:01:45.04")
    assertNoDiff(formatRa(hms2deg("01:01:59.999"), 2), "01:02:00.00")
    assertNoDiff(formatRa(hms2deg("23:59:59.999999"), 2), "00:00:00.00")
    assertNoDiff(formatRa(hms2deg("01:00:00.5"), 0), "01:00:01")
    assertNoDiff(formatRa(hms2deg("12:34:56.123456"), 6), "12:34:56.123456")
    assertNoDiff(formatRa(-15.0, 3), "23:00:00.000")
  }

  test("formatDec rounds with carry") {
    assertNoDiff(formatDec(dms2deg("+20:55:43.744800"), 1), "+20:55:43.7")
    assertNoDiff(formatDec(dms2deg("+17:33:56.39"), 1), "+17:33:56.4")
    assertNoDiff(formatDec(dms2deg("-17:33:56.39"), 1), "-17:33:56.4")
    assertNoDiff(formatDec(dms2deg("+20:55:59.999"), 1), "+20:56:00.0")
    assertNoDiff(formatDec(dms2deg("+89:59:59.999"), 1), "+90:00:00.0")
    assertNoDiff(formatDec(dms2deg("-05:00:00.5"), 0), "-05:00:01")
    assertNoDiff(formatDec(23.4375, 2), "+23:26:15.00")
    // A value that rounds to zero has a + sign
    assertNoDiff(formatDec(-0.00000001, 1), "+00:00:00.0")
  }

  test("formatRa and formatDec reject invalid decimals") {
    interceptMessage[IllegalArgumentException]("Invalid decimals: 7 (must be 0 to 6)")(
      formatRa(0, 7)
    )
    interceptMessage[IllegalArgumentException]("Invalid decimals: -1 (must be 0 to 6)")(
      formatDec(0, -1)
    )
  }

  test("angularSeparation in arcseconds") {
    assertEquals(angularSeparation(30, -30, 30, -30), 0.0)
    assertEqualsDouble(angularSeparation(30, -30, 30, -30 + 10.0 / 3600), 10.0, 1e-5)
    // One second of RA at declination 60 is half an arcsecond on the sky
    assertEqualsDouble(angularSeparation(30, 60, 30 + 1.0 / 3600, 60), 0.5, 1e-5)
    assertEqualsDouble(angularSeparation(0, 0, 180, 0), 648000.0, 1e-5)
    interceptMessage[IllegalArgumentException]("Invalid declination: 95"):
      angularSeparation(0, 95, 0, 0)
  }

  test("bandInfo uses the ODB band names") {
    val u = bandInfo("SLOAN_U").get
    assertNoDiff(u.shortName, "u")
    assertNoDiff(u.longName, "UV")
    assertEquals((u.start, u.center, u.end), (333000, 356000, 379000))
    assertNoDiff(bandInfo("GAIA_BP").get.shortName, "G_BP")
    assertNoDiff(bandInfo("AP").get.shortName, "AP")
    assertEquals(bandInfo("K").get.center, 2200000)

    val odbBands = List("SLOAN_U",
                        "SLOAN_G",
                        "SLOAN_R",
                        "SLOAN_I",
                        "SLOAN_Z",
                        "U",
                        "B",
                        "V",
                        "R",
                        "I",
                        "Y",
                        "J",
                        "H",
                        "K",
                        "L",
                        "M",
                        "N",
                        "Q",
                        "AP",
                        "GAIA",
                        "GAIA_BP",
                        "GAIA_RP"
    )
    assertEquals(odbBands.filter(bandInfo(_).isEmpty), Nil)

    assertEquals(bandInfo("SloanU").toOption, None)
    assertEquals(bandInfo("X").toOption, None)
  }

  test("imageQualityArcseconds uses the ODB preset names") {
    assertEquals(imageQualityArcseconds("POINT_EIGHT").toOption, Some(0.8))
    assertEquals(imageQualityArcseconds("TWO_POINT_ZERO").toOption, Some(2.0))
    val presets = List("POINT_THREE",
                       "POINT_FOUR",
                       "POINT_SIX",
                       "POINT_EIGHT",
                       "ONE_POINT_ZERO",
                       "ONE_POINT_TWO",
                       "ONE_POINT_FIVE",
                       "TWO_POINT_ZERO"
    )
    assertEquals(presets.flatMap(imageQualityArcseconds(_).toOption),
                 List(0.3, 0.4, 0.6, 0.8, 1.0, 1.2, 1.5, 2.0)
    )
    assertEquals(imageQualityArcseconds("point_eight").toOption, None)
  }

  test("cloudExtinctionPercentile uses the ODB preset names") {
    val presets = List("ZERO",
                       "POINT_ONE",
                       "POINT_THREE",
                       "POINT_FIVE",
                       "ONE_POINT_ZERO",
                       "TWO_POINT_ZERO",
                       "THREE_POINT_ZERO"
    )
    assertEquals(presets.flatMap(cloudExtinctionPercentile(_).toOption),
                 List(50.0, 55, 70, 75, 80, 95, 100)
    )
    assertEquals(cloudExtinctionPercentile("X").toOption, None)
  }

  test("skyBackgroundPercentile uses the ODB names") {
    val values = List("DARKEST", "DARK", "GRAY", "BRIGHT")
    assertEquals(values.flatMap(skyBackgroundPercentile(_).toOption), List(20.0, 50, 80, 100))
    assertEquals(skyBackgroundPercentile("darkest").toOption, None)
  }

  test("waterVaporPercentile uses the ODB names") {
    val values = List("VERY_DRY", "DRY", "MEDIAN", "WET")
    assertEquals(values.flatMap(waterVaporPercentile(_).toOption), List(20.0, 50, 80, 100))
    assertEquals(waterVaporPercentile("X").toOption, None)
  }

  test("parseAttachmentId") {
    assertEquals(parseAttachmentId("a-1").toOption, Some("a-1"))
    assertEquals(parseAttachmentId("a-ff").toOption, Some("a-ff"))
    assertEquals(parseAttachmentId("invalid").toOption, None)
    assertEquals(parseAttachmentId("o-1").toOption, None)
  }

  test("parseCallForProposalsId") {
    assertEquals(parseCallForProposalsId("c-1").toOption, Some("c-1"))
    assertEquals(parseCallForProposalsId("c-abc").toOption, Some("c-abc"))
    assertEquals(parseCallForProposalsId("invalid").toOption, None)
    assertEquals(parseCallForProposalsId("a-1").toOption, None)
  }

  test("parseConfigurationRequestId") {
    assertEquals(parseConfigurationRequestId("x-1").toOption, Some("x-1"))
    assertEquals(parseConfigurationRequestId("invalid").toOption, None)
    assertEquals(parseConfigurationRequestId("a-1").toOption, None)
  }

  test("parseDatasetId") {
    assertEquals(parseDatasetId("d-1").toOption, Some("d-1"))
    assertEquals(parseDatasetId("invalid").toOption, None)
    assertEquals(parseDatasetId("a-1").toOption, None)
  }

  test("parseExecutionEventId") {
    assertEquals(parseExecutionEventId("e-1").toOption, Some("e-1"))
    assertEquals(parseExecutionEventId("invalid").toOption, None)
    assertEquals(parseExecutionEventId("a-1").toOption, None)
  }

  test("parseGroupId") {
    assertEquals(parseGroupId("g-1").toOption, Some("g-1"))
    assertEquals(parseGroupId("invalid").toOption, None)
    assertEquals(parseGroupId("a-1").toOption, None)
  }

  test("parseObservationId") {
    assertEquals(parseObservationId("o-1").toOption, Some("o-1"))
    assertEquals(parseObservationId("o-abc").toOption, Some("o-abc"))
    assertEquals(parseObservationId("invalid").toOption, None)
    assertEquals(parseObservationId("p-1").toOption, None)
  }

  test("parseProgramId") {
    assertEquals(parseProgramId("p-1").toOption, Some("p-1"))
    assertEquals(parseProgramId("p-ff").toOption, Some("p-ff"))
    assertEquals(parseProgramId("invalid").toOption, None)
    assertEquals(parseProgramId("o-1").toOption, None)
  }

  test("parseProgramNoteId") {
    assertEquals(parseProgramNoteId("n-1").toOption, Some("n-1"))
    assertEquals(parseProgramNoteId("invalid").toOption, None)
    assertEquals(parseProgramNoteId("a-1").toOption, None)
  }

  test("parseProgramUserId") {
    assertEquals(parseProgramUserId("m-1").toOption, Some("m-1"))
    assertEquals(parseProgramUserId("invalid").toOption, None)
    assertEquals(parseProgramUserId("a-1").toOption, None)
  }

  test("parseStandardRoleId") {
    assertEquals(parseStandardRoleId("r-1").toOption, Some("r-1"))
    assertEquals(parseStandardRoleId("invalid").toOption, None)
    assertEquals(parseStandardRoleId("a-1").toOption, None)
  }

  test("parseTargetId") {
    assertEquals(parseTargetId("t-1").toOption, Some("t-1"))
    assertEquals(parseTargetId("t-ff").toOption, Some("t-ff"))
    assertEquals(parseTargetId("invalid").toOption, None)
    assertEquals(parseTargetId("o-1").toOption, None)
  }

  test("parseUserId") {
    assertEquals(parseUserId("u-1").toOption, Some("u-1"))
    assertEquals(parseUserId("invalid").toOption, None)
    assertEquals(parseUserId("a-1").toOption, None)
  }

  test("parseVisitId") {
    assertEquals(parseVisitId("v-1").toOption, Some("v-1"))
    assertEquals(parseVisitId("invalid").toOption, None)
    assertEquals(parseVisitId("a-1").toOption, None)
  }

  test("parseDmsString") {
    assertEquals(parseDmsString("+00:00:00.000000").toOption, Some("+00:00:00.00"))
    assertEquals(parseDmsString("+15:00:00.00").toOption, Some("+15:00:00.00"))
    assertEquals(parseDmsString("-15:00:00.00").toOption, Some("-15:00:00.00"))
    assertEquals(parseDmsString("-38:00:00.00").toOption, Some("-38:00:00.00"))
    assertEquals(parseDmsString("invalid").toOption, None)
    assertEquals(parseDmsString("000:00:00.000").toOption, None)
  }

  test("parseHmsString") {
    // Canonical output format is HH:MM:SS.MMMMMM
    assertEquals(parseHmsString("00:00:00.000").toOption, Some("00:00:00.000"))
    assertEquals(parseHmsString("01:00:00.000").toOption, Some("01:00:00.000"))
    assertEquals(parseHmsString("12:00:00.000").toOption, Some("12:00:00.000"))
    assertEquals(parseHmsString("invalid").toOption, None)
  }

  test("parseEpochString") {
    // Only Julian scheme is supported; valid milliyear range is [1972000, 3000999]
    assertEquals(parseEpochString("J2000.000").toOption, Some("J2000.000"))
    assertEquals(parseEpochString("J2025.000").toOption, Some("J2025.000"))
    assertEquals(parseEpochString("B1950.000").toOption, None)
    assertEquals(parseEpochString("invalid").toOption, None)
  }

  test("toRightAscension") {
    // hms/HMS format: HH:MM:SS.MMMMMM (6 sub-second digits)
    val ra0 = toRightAscension(0.0)
    assertNoDiff(ra0.hms, "00:00:00.000")
    assertEquals(ra0.degrees, 0.0)
    assertEquals(ra0.hours, 0.0)
    assertNoDiff(ra0.microseconds.toString(), "0")

    val ra180 = toRightAscension(180.0)
    assertNoDiff(ra180.hms, "12:00:00.000")
    assertEquals(ra180.degrees, 180.0)
    assertEquals(ra180.hours, 12.0)
  }

  test("toRightAscension keeps double precision") {
    val ra = toRightAscension(187.70593)
    assertEquals(ra.degrees, 187.70593)
    assertEquals(ra.hours, 12.513728666666667)

    // Must not round up to a full circle
    val raWrap = toRightAscension(359.99999)
    assertEquals(raWrap.degrees, 359.99999)
    assertEquals(raWrap.hours, 23.999999333333335)
  }

  test("toDeclination") {
    // dms format: +/-DD:MM:SS.MMM (3 sub-second digits, always signed)
    val dec0 = toDeclination(0.0)
    assertNoDiff(dec0.dms, "+00:00:00.00")
    assertEquals(dec0.degrees, 0.0)
    assertNoDiff(dec0.microarcseconds.toString(), "0")

    val dec45 = toDeclination(45.0)
    assertNoDiff(dec45.dms, "+45:00:00.00")
    assertEquals(dec45.degrees, 45.0)

    val decOverflow = toDeclination(179.0)
    assertNoDiff(decOverflow.dms, "+01:00:00.00")
    assertEquals(decOverflow.degrees, 1.0)
    assertNoDiff(decOverflow.microarcseconds.toString(), "3600000000")

    val decNeg = toDeclination(-30.0)
    assertNoDiff(decNeg.dms, "-30:00:00.00")
    assertEquals(decNeg.degrees, -30.0)
    assertEquals(decNeg.microarcseconds.toString(), "1188000000000")

    // An angle in [270, 360) is a negative declination: dms is signed and
    // degrees is the signed value in [-90, 90], not the equivalent positive angle.
    val decWrap = toDeclination(350.9658694444444)
    assertNoDiff(decWrap.dms, "-09:02:02.87")
    assertEquals(decWrap.degrees, -9.034130555555556)
  }

  test("toAngle") {
    // dms format: DD:MM:SS.MMMMMM (6 sub-second digits, no sign)
    val a0 = toAngle(0.0)
    assertNoDiff(a0.dms, "00:00:00.000")
    assertEquals(a0.degrees, 0.0)
    assertEquals(a0.arcseconds, 0.0)

    val a90 = toAngle(90.0)
    assertNoDiff(a90.dms, "90:00:00.000")
    assertEquals(a90.degrees, 90.0)
    assertEquals(a90.arcseconds, 324000.0)
  }

  test("toProperMotion") {
    val pm = toProperMotion(1000, -500)
    assertNoDiff(pm.ra.microarcsecondsPerYear.toString(), "1000")
    assertNoDiff(pm.dec.microarcsecondsPerYear.toString(), "-500")
    assertEquals(pm.ra.milliarcsecondsPerYear, 1.0)
    assertEquals(pm.dec.milliarcsecondsPerYear, -0.5)
  }
}
