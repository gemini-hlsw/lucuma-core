// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.util

import lucuma.core.enums.Site
import lucuma.core.model.ObservingNight
import lucuma.core.util.time.format.*

import java.time.Duration
import java.time.Instant
import java.time.LocalDate

class TimeFormatSuite extends munit.FunSuite:

  private def night(site: Site, end: String): ObservingNight =
    ObservingNight.fromSiteAndLocalDate(site, LocalDate.parse(end))

  test("a night shows its site and both dates"):
    assertEquals(formatNight(night(Site.GN, "2026-11-21")), "Gemini North, night of 2026 Nov 20–21")
    assertEquals(formatNight(night(Site.GS, "2026-03-05")), "Gemini South, night of 2026 Mar 4–5")

  test("a night across two months names both months"):
    assertEquals(formatNight(night(Site.GS, "2026-12-01")), "Gemini South, night of 2026 Nov 30–Dec 1")

  test("a night across two years names both years"):
    assertEquals(formatNight(night(Site.GN, "2027-01-01")), "Gemini North, night of 2026 Dec 31–2027 Jan 1")

  test("a duration shows its two largest units"):
    assertEquals(formatDuration(Duration.ofSeconds(30)), "< 1 min")
    assertEquals(formatDuration(Duration.ofMinutes(45)), "45 min")
    assertEquals(formatDuration(Duration.ofHours(5)), "5 h")
    assertEquals(formatDuration(Duration.ofMinutes(200)), "3 h 20 min")
    assertEquals(formatDuration(Duration.ofHours(195).plusMinutes(10)), "8 d 3 h")

  test("site time zone abbreviations"):
    assertEquals(zoneAbbreviation(Site.GN, Instant.parse("2026-07-01T00:00:00Z")), "HST")
    assertEquals(zoneAbbreviation(Site.GS, Instant.parse("2026-07-01T00:00:00Z")), "CLT")
    assertEquals(zoneAbbreviation(Site.GS, Instant.parse("2026-01-15T00:00:00Z")), "CLST")

  test("a time shows in UTC and in the site's time"):
    val t = Timestamp.unsafeFromInstantTruncated(Instant.parse("2026-11-22T06:30:00Z"))
    assertEquals(formatTimestamp(t, Some(Site.GN)), "2026 Nov 22 06:30 UTC (Nov 21 20:30 HST)")
    assertEquals(formatTimestamp(t), "2026 Nov 22 06:30 UTC")
