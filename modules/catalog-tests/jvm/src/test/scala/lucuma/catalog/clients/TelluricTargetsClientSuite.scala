// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.catalog.clients

import cats.data.EitherNec
import cats.effect.*
import cats.effect.testkit.TestControl
import eu.timepit.refined.types.string.NonEmptyString
import io.circe.Json
import lucuma.catalog.CatalogTargetResult
import lucuma.catalog.telluric.TelluricSearchInput
import lucuma.catalog.telluric.TelluricTargetsClient
import lucuma.catalog.votable.CatalogProblem
import lucuma.core.math.Coordinates
import lucuma.core.model.TelluricType
import lucuma.core.util.TimeSpan
import munit.CatsEffectSuite
import org.http4s.Response
import org.http4s.Status
import org.http4s.circe.*
import org.http4s.client.Client
import org.http4s.syntax.literals.*
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.noop.NoOpFactory
import org.typelevel.otel4s.trace.Tracer.Implicits.noop

import scala.concurrent.duration.*

class TelluricTargetsClientSuite extends CatsEffectSuite:

  given LoggerFactory[IO] = NoOpFactory[IO]

  def star(id: String, ra: Double, dec: Double, order: String): Json =
    Json.obj(
      "ID"       -> Json.fromString(id),
      "spType"   -> Json.fromString("A0V"),
      "RA"       -> Json.fromDoubleOrNull(ra),
      "Dec"      -> Json.fromDoubleOrNull(dec),
      "Distance" -> Json.fromDoubleOrNull(3.1),
      "Hmag"     -> Json.fromDoubleOrNull(8.6),
      "Score"    -> Json.fromDoubleOrNull(0.25),
      "Order"    -> Json.fromString(order),
      "SED"      -> Json.fromString("A0V_calspec.nm")
    )

  val twoStars: Json =
    Json.obj(
      "data" -> Json.obj(
        "search" -> Json.arr(
          star("HD  80317", 139.62776504112, -21.60627583255, "Before"),
          star("HD  92079", 159.41366121342, -17.82068342455, "After")
        )
      )
    )

  val telluricHttp: Client[IO] =
    Client[IO](_ => Resource.pure(Response[IO](Status.Ok).withEntity(twoStars)))

  val input: TelluricSearchInput =
    TelluricSearchInput(Coordinates.Zero,
                        TimeSpan.FromHours.getOption(1).get,
                        BigDecimal(8),
                        TelluricType.Hot
    )

  def simbad(lookup: IO[EitherNec[CatalogProblem, CatalogTargetResult]]): SimbadClient[IO] =
    new SimbadClient[IO]:
      def search(name: NonEmptyString): IO[EitherNec[CatalogProblem, CatalogTargetResult]] =
        lookup

      def search(
        term:       NonEmptyString,
        wildcard:   Boolean,
        maxResults: Option[Int]
      ): IO[List[CatalogTargetResult]] =
        IO.pure(Nil)

  def searchWith(simbadClient: SimbadClient[IO], simbadTimeout: FiniteDuration) =
    TestControl.executeEmbed:
      TelluricTargetsClient
        .build[IO](
          uri"https://telluric-targets.gpp.gemini.edu/",
          telluricHttp,
          simbadClient,
          simbadTimeout
        )
        .flatMap(_.searchTarget(input))
        .timed

  test("a hanging simbad lookup falls back to the telluric star"):
    searchWith(simbad(IO.never), 5.seconds)
      .map: (elapsed, results) =>
        assertEquals(results.map(_._1.simbadName.value), List("HD  80317", "HD  92079"))
        assert(results.forall(_._2.isEmpty))
        assertEquals(elapsed, 5.seconds)

  test("simbad lookups run in parallel"):
    val slow = IO.sleep(1.second) *> IO.raiseError(new RuntimeException("down"))
    searchWith(simbad(slow), 10.seconds)
      .map: (elapsed, results) =>
        assertEquals(results.length, 2)
        assertEquals(elapsed, 1.second)
