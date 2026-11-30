// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.catalog.telluric

import cats.Applicative
import cats.effect.Temporal
import cats.effect.implicits.*
import cats.syntax.all.*
import clue.http4s.Http4sHttpBackend
import clue.http4s.Http4sHttpClient
import clue.syntax.*
import io.circe.syntax.*
import lucuma.catalog.CatalogTargetResult
import lucuma.catalog.clients.SimbadClient
import org.http4s.Uri
import org.http4s.client.Client
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.syntax.*
import org.typelevel.otel4s.trace.Tracer

import scala.concurrent.duration.*

/**
 * Client for the telluric targets service
 */
trait TelluricTargetsClient[F[_]]:
  def search(input: TelluricSearchInput): F[List[TelluricStar]]

  def searchTarget(
    input: TelluricSearchInput
  ): F[List[(TelluricStar, Option[CatalogTargetResult])]]

object TelluricTargetsClient:
  val DefaultSimbadTimeout: FiniteDuration = 5.seconds

  /**
   * @param simbadTimeout
   *   limit for each simbad lookup. Simbad only enriches the star, so a slow or failing lookup
   *   falls back to the star returned by the telluric service.
   */
  def build[F[_]: {Temporal, Tracer as T, LoggerFactory as LF}](
    uri:           Uri,
    client:        Client[F],
    simbadClient:  SimbadClient[F],
    simbadTimeout: FiniteDuration = DefaultSimbadTimeout
  ): F[TelluricTargetsClient[F]] =
    given Logger[F] = LF.getLoggerFromName("tellurics-catalog-client")

    given Http4sHttpBackend[F] = Http4sHttpBackend[F](client)

    Http4sHttpClient
      .of[F, Unit](uri)
      .map: http =>
        new TelluricTargetsClient[F]:
          override def search(input: TelluricSearchInput): F[List[TelluricStar]] =
            val encodedVars = TelluricSearchQuery.varEncoder(input).asJson

            T.span("query telluric server")
              .surround:
                for {
                  _        <- debug"Telluric targets call: $uri ${encodedVars.noSpaces}"
                  response <- http
                                .request(TelluricSearchQuery)
                                .withInput(input)
                                .raiseGraphQLErrors
                  _        <- debug"GraphQL response: $response"
                } yield response

          override def searchTarget(
            input: TelluricSearchInput
          ): F[List[(TelluricStar, Option[CatalogTargetResult])]] =
            T.span("query telluric and simbad server")
              .surround:
                for {
                  telluricStars <- search(input)
                  results       <-
                    telluricStars.parTraverse: star =>
                      simbadClient
                        .search(star.simbadName)
                        .timeout(simbadTimeout)
                        .map(_.toOption)
                        // If simbad lookup fails return the base star
                        .handleErrorWith: e =>
                          warn"Simbad lookup failed for ${star.simbadName.value}, using the telluric star: ${e.getMessage}"
                            .as(none)
                        .map(result => (star, result))
                } yield results

  def noop[F[_]: Applicative]: TelluricTargetsClient[F] = new TelluricTargetsClient[F]:
    def search(input: TelluricSearchInput): F[List[TelluricStar]] =
      List.empty.pure[F]

    def searchTarget(
      input: TelluricSearchInput
    ): F[List[(TelluricStar, Option[CatalogTargetResult])]] =
      List.empty.pure[F]
