// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.util

import cats.syntax.all.*
import lucuma.core.enums.Site
import lucuma.core.model.ObservingNight
import org.typelevel.cats.time.*

import java.time.Duration
import java.time.Instant
import java.time.LocalDate
import java.time.LocalDateTime
import java.time.LocalTime
import java.time.OffsetDateTime
import java.time.OffsetTime
import java.time.ZoneOffset
import java.time.ZonedDateTime
import java.time.format.DateTimeFormatter
import java.time.temporal.Temporal
import java.time.temporal.TemporalUnit

object time:
  private def roundTemporalTo[T <: Temporal](
    temporal: T,
    units: TemporalUnit,
    truncate: (T, TemporalUnit) => T,
    plus: (T, Long, TemporalUnit) => T,
    repeatEvery: Option[Duration] = none
  ): T =
      val floor = truncate(temporal, units)
      val ceil = plus(floor, 1, units)
      val distToFloor = Duration.between(floor, temporal)
      val distToCeil = Duration.between(temporal, ceil)
      // Types with just time and no date repeat themselves, so we have to take that into account.
      val distToCeilFixed = if(distToCeil.isNegative) repeatEvery.get.plus(distToCeil) else distToCeil
      if( distToFloor < distToCeilFixed) floor else ceil

  extension (zdt: ZonedDateTime)
    /** Round a ZonedDateTime to the nearest value of the specified unit. */
    def roundTo(units: TemporalUnit): ZonedDateTime =
      roundTemporalTo(zdt, units, _.truncatedTo(_), _.plus(_, _))

  extension (i: Instant)
    /** Round an Instant to the nearest value of the specified unit. */
    def roundTo(units: TemporalUnit): Instant =
      roundTemporalTo(i, units, _.truncatedTo(_), _.plus(_, _))
    def toTimestampBounds: Instant =
      Timestamp.fromInstantTruncatedAndBounded(i).toInstant

  extension (ldt: LocalDateTime)
    /** Round a LocalDateTime to the nearest value of the specified unit. */
    def roundTo(units: TemporalUnit): LocalDateTime =
      roundTemporalTo(ldt, units, _.truncatedTo(_), _.plus(_, _))

  extension (lt: LocalTime)
    /** Round a LocalTime to the nearest value of the specified unit. */
    def roundTo(units: TemporalUnit): LocalTime =
      roundTemporalTo(lt, units, _.truncatedTo(_), _.plus(_, _), Duration.ofDays(1).some)

  extension (odt: OffsetDateTime)
    /** Round an OffsetDateTime to the nearest value of the specified unit. */
    def roundTo(units: TemporalUnit): OffsetDateTime =
      roundTemporalTo(odt, units, _.truncatedTo(_), _.plus(_, _))

  extension (ot: OffsetTime)
    /** Round an OffsetTime to the nearest value of the specified unit. */
    def roundTo(units: TemporalUnit): OffsetTime =
      roundTemporalTo(ot, units, _.truncatedTo(_), _.plus(_, _), Duration.ofDays(1).some)

  object format:
    val DateFormat = "yyyy-MMM-dd"
    val TimeFormat = "HH:mm"

    val GppDateFormatter: DateTimeFormatter = DateTimeFormatter.ofPattern(DateFormat)

    val GppTimeFormatter: DateTimeFormatter = DateTimeFormatter.ofPattern(TimeFormat)

    val GppTimeTZFormatter: DateTimeFormatter =
      DateTimeFormatter.ofPattern(TimeFormat).withZone(ZoneOffset.UTC)

    val GppTimeTZFormatterWithZone: DateTimeFormatter =
      DateTimeFormatter.ofPattern("HH:mm 'UTC'").withZone(ZoneOffset.UTC)

    val IsoUTCFormatter: DateTimeFormatter =
      DateTimeFormatter.ISO_OFFSET_DATE_TIME.withZone(ZoneOffset.UTC)

    val UtcFormatter: DateTimeFormatter =
      DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss").withZone(ZoneOffset.UTC)

    private val YearMonthDay: DateTimeFormatter = DateTimeFormatter.ofPattern("yyyy MMM d")
    private val MonthDay: DateTimeFormatter     = DateTimeFormatter.ofPattern("MMM d")
    private val UtcDateTime: DateTimeFormatter  = DateTimeFormatter.ofPattern("yyyy MMM d HH:mm")
    private val SiteDateTime: DateTimeFormatter = DateTimeFormatter.ofPattern("MMM d HH:mm")

    /**
     * A night as its site and its two dates, for example "Gemini North, night
     * of 2026 Nov 20–21".  The night's date is the one on which it ends.
     */
    def formatNight(night: ObservingNight): String =
      val end: LocalDate   = night.toLocalDate
      val start: LocalDate = end.minusDays(1)
      val endText: String  =
        if start.getYear =!= end.getYear then end.format(YearMonthDay)
        else if start.getMonthValue =!= end.getMonthValue then end.format(MonthDay)
        else end.getDayOfMonth.toString
      s"${night.site.longName}, night of ${start.format(YearMonthDay)}–$endText"

    /**
     * A duration by its two largest units, for example "8 d 3 h", "3 h 20 min"
     * or "45 min", leaving out a second unit that is zero.  Less than a minute
     * is "< 1 min".
     */
    def formatDuration(duration: Duration): String =
      val minutes = duration.toMinutes
      if minutes < 1 then "< 1 min"
      else
        List(minutes / 1440 -> "d", (minutes % 1440) / 60 -> "h", minutes % 60 -> "min")
          .dropWhile(_._1 === 0L)
          .take(2)
          .filter(_._1 > 0L)
          .map((n, unit) => s"$n $unit")
          .mkString(" ")

    /**
     * The site's time zone abbreviation at an instant: HST for Gemini North,
     * which has no daylight saving time, and CLT or CLST for Gemini South.
     * They are spelled out because zone names aren't available on Scala.js
     * (the "z" pattern prints "null" there), and on the JVM they depend on
     * the locale: an en_US JVM gives "GMT-04:00" for Gemini South.  Only the
     * zone rules, which decide between CLT and CLST, are used.
     */
    def zoneAbbreviation(site: Site, instant: Instant): String =
      site match
        case Site.GN => "HST"
        case Site.GS =>
          if site.timezone.getRules.isDaylightSavings(instant) then "CLST" else "CLT"

    /**
     * A time in UTC, followed by the site's local time when there is a site,
     * for example "2026 Nov 22 06:30 UTC (Nov 21 20:30 HST)".
     */
    def formatTimestamp(timestamp: Timestamp, site: Option[Site] = None): String =
      val instant = timestamp.toInstant
      val utc     = s"${instant.atZone(ZoneOffset.UTC).format(UtcDateTime)} UTC"
      site.fold(utc): s =>
        s"$utc (${instant.atZone(s.timezone).format(SiteDateTime)} ${zoneAbbreviation(s, instant)})"
