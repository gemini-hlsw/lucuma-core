// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.util

import cats.kernel.laws.discipline.*
import cats.syntax.either.*
import cats.syntax.option.*
import cats.syntax.order.*
import lucuma.core.arb.ArbTime.given
import lucuma.core.optics.laws.discipline.*
import lucuma.core.util.arb.ArbTimeSpan.given
import lucuma.core.util.arb.ArbTimestamp
import lucuma.core.util.arb.ArbTimestamp.given
import monocle.law.discipline.PrismTests
import munit.*
import org.scalacheck.Arbitrary
import org.scalacheck.Gen
import org.scalacheck.Prop.*
import org.typelevel.cats.time.*

import java.time.Instant
import java.time.ZoneOffset.UTC
import java.time.ZonedDateTime

class TimestampSuite extends DisciplineSuite {

  // Laws
  checkAll("Timestamp", OrderTests[Timestamp].order)
  checkAll("Timestamp.FromString", FormatTests(Timestamp.FromString).formatWith(ArbTimestamp.genTimestampString))
  checkAll("Timestamp.FromInstant", PrismTests(Timestamp.FromInstant))
  checkAll("Timestamp.FromLocalDateTime", PrismTests(Timestamp.FromLocalDateTime))

  test("Construction should truncate Instant nanoseconds to microseconds") {
    forAll { (i: Timestamp) =>
      i.toInstant.getNano % 1000L == 0
    }
  }

  test("Out of range dates are rejected") {
    implicit val arbInt: Arbitrary[Int] =
      Arbitrary {
        Gen.frequency((1, Gen.choose(-999999999, 999999999)), (1, Gen.choose(-4712, 294275)))
      }

    forAll { (y: Int) =>
      val i = ZonedDateTime.of(y, 1, 1, 0, 0, 0, 0, UTC).toInstant
      val t = Timestamp.fromInstant(i)

      assert(
        t.isEmpty == (i.isBefore(Timestamp.Min.toInstant) || i.isAfter(Timestamp.Max.toInstant))
      )
    }
  }

  test("Construction at microsecond precision only") {
    val inst = ZonedDateTime.of(2022, 8, 29, 12, 0, 0, 1, UTC).toInstant
    assertEquals(Option.empty[Timestamp], Timestamp.fromInstant(inst))
  }

  test("Parse options") {
    val ts = List(
      Timestamp.parse("1863-07-03 03:00:00"),
      Timestamp.parse("1863-07-03T03:00:00Z"),
      Timestamp.parse("1863-07-03 03:00:00.0"),
      Timestamp.parse("1863-07-03T03:00:00.0Z"),
      Timestamp.parse("1863-07-03 03:00:00.00"),
      Timestamp.parse("1863-07-03T03:00:00.00Z"),
      Timestamp.parse("1863-07-03 03:00:00.000"),
      Timestamp.parse("1863-07-03T03:00:00.000Z"),
      Timestamp.parse("1863-07-03 03:00:00.0000"),
      Timestamp.parse("1863-07-03T03:00:00.0000Z"),
      Timestamp.parse("1863-07-03 03:00:00.00000"),
      Timestamp.parse("1863-07-03T03:00:00.00000Z"),
      Timestamp.parse("1863-07-03 03:00:00.000000"),
      Timestamp.parse("1863-07-03T03:00:00.000000Z")
    )
    val expected = Instant.parse("1863-07-03T03:00:00Z")

    assert(ts.forall(_.toOption.map(_.toInstant) == Some(expected)))
  }

  test("Parse sub-microsecond fails") {
    val s = "1863-07-03 03:00:00.0000000"
    assertEquals(s"Could not parse as a Timestamp: $s".asLeft[Timestamp], Timestamp.parse(s))
  }

  property("Round-trip parse / format") {
    forAll { (t0: Timestamp) =>
      assertEquals(t0.some, Timestamp.parse(t0.format).toOption)
    }
  }

  property("intervalUntil") {
    forAll { (t0: Timestamp, t1: Timestamp) =>
      val ti = t0.intervalUntil(t1)
      assert(t0 < t1 == ti.nonEmpty)
    }
  }

  property("boundedAdd") {
    forAll: (t: Timestamp, ts: TimeSpan) =>
      assertEquals(t +| ts, t.plusMicrosOption(ts.toMicroseconds).getOrElse(Timestamp.Max))
  }

  property("boundedSubtract") {
    forAll: (t: Timestamp, ts: TimeSpan) =>
      assertEquals(t -| ts, t.plusMicrosOption(- ts.toMicroseconds).getOrElse(Timestamp.Min))
  }

  // Microseconds since the epoch, exactly.
  private def epochMicros(t: Timestamp): BigInt =
    BigInt(t.epochSecond) * 1000000 + t.µs

  property("plusMicrosOption agrees with exact arithmetic, including past about 292 years") {
    val genMicros: Gen[Long] =
      Gen.oneOf(Arbitrary.arbitrary[Long], Gen.choose(-1000000000000000L, 1000000000000000L))
    forAll(Arbitrary.arbitrary[Timestamp], genMicros): (t: Timestamp, d: Long) =>
      val sum      = epochMicros(t) + d
      val expected =
        Option.when(epochMicros(Timestamp.Min) <= sum && sum <= epochMicros(Timestamp.Max)):
          val (s, r) = sum /% 1000000
          val (sec, µs) = if r < 0 then (s - 1, r + 1000000) else (s, r)
          Timestamp.unsafeFromInstant(Instant.ofEpochSecond(sec.toLong, µs.toLong * 1000))
      assertEquals(t.plusMicrosOption(d), expected)
  }

  test("plusMicrosOption past about 292 years") {
    // 10^16 µs is about 317 years, which overflowed when converted to nanoseconds.
    assertEquals(
      Timestamp.Epoch.plusMicrosOption(10000000000000000L),
      Timestamp.fromInstant(Instant.EPOCH.plusSeconds(10000000000L))
    )
  }

  test("boundedAdd caps the longest time span at Max") {
    assertEquals(Timestamp.Epoch +| TimeSpan.Max, Timestamp.Max)
    assertEquals(Timestamp.Epoch -| TimeSpan.Max, Timestamp.Min)
  }

  test("plusSecondsOption beyond Instant's range is None") {
    assertEquals(Timestamp.Epoch.plusSecondsOption(Long.MaxValue), None)
    assertEquals(Timestamp.Epoch.plusSecondsOption(Long.MinValue), None)
  }
}
