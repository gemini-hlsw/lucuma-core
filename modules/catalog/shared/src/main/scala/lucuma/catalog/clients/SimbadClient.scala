// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.catalog.clients

import cats.Applicative
import cats.data.EitherNec
import cats.data.NonEmptyChain
import cats.effect.Temporal
import cats.effect.syntax.all.*
import cats.syntax.all.*
import eu.timepit.refined.types.string.NonEmptyString
import lucuma.catalog.CatalogTargetResult
import lucuma.catalog.simbad.SEDMatcher
import lucuma.catalog.votable.CatalogAdapter
import lucuma.catalog.votable.CatalogProblem
import lucuma.catalog.votable.CatalogSearch
import lucuma.core.syntax.effect.raceAllToSuccess
import org.http4s.Method
import org.http4s.Request
import org.http4s.Uri
import org.http4s.client.Client
import org.http4s.syntax.literals.*

import scala.concurrent.duration.*

trait SimbadClient[F[_]]:
  /**
   * Simbad search for an exact match target.
   */
  def search(name: NonEmptyString): F[EitherNec[CatalogProblem, CatalogTargetResult]]

  /**
   * Simbad search supporting wildcards.
   */
  def search(
    term:       NonEmptyString,
    wildcard:   Boolean,
    maxResults: Option[Int]
  ): F[List[CatalogTargetResult]]

object SimbadClient:
  val SimbadStrasbourg: Uri  = uri"http://simbad.u-strasbg.fr/simbad/sim-id"
  val SimbadHarvard: Uri     = uri"https://simbad.cfa.harvard.edu/simbad/sim-id"
  val SimbadSouthAfrica: Uri = uri"https://simbad.idia.ac.za/simbad/sim-id"

  val DefaultEndpoints: NonEmptyChain[Uri] =
    NonEmptyChain.of(SimbadStrasbourg, SimbadHarvard, SimbadSouthAfrica)

  val DefaultTimeout: FiniteDuration = 20.seconds

  /**
   * @param timeout
   *   limit for each endpoint, so a hanging one cannot hold up a lookup the others already lost.
   */
  def build[F[_]: Temporal](
    httpClient: Client[F],
    sedMatcher: SEDMatcher,
    modUri:     Uri => Uri = identity,
    endpoints:  NonEmptyChain[Uri] = DefaultEndpoints,
    timeout:    FiniteDuration = DefaultTimeout
  ): SimbadClient[F] = new SimbadClient[F]:

    def search(name: NonEmptyString): F[EitherNec[CatalogProblem, CatalogTargetResult]] =
      multiEndpointQuery(buildSearchUri(_, name, wildcard = false, maxResults = None)).map:
        results =>
          results.headOption match
            case Some(result) => result
            case None         => CatalogProblem.GenericError(s"No results for $name").leftNec

    def search(
      term:       NonEmptyString,
      wildcard:   Boolean,
      maxResults: Option[Int]
    ): F[List[CatalogTargetResult]] =
      multiEndpointQuery(buildSearchUri(_, term, wildcard, maxResults)).map: results =>
        results.collect { case Right(r) => r }

    private def multiEndpointQuery(
      buildUri: Uri => Uri
    ): F[List[EitherNec[CatalogProblem, CatalogTargetResult]]] =
      endpoints
        .map(endpoint => querySimbad(buildUri(endpoint)).timeout(timeout))
        .raceAllToSuccess

    private def querySimbad(
      queryUri: Uri
    ): F[List[EitherNec[CatalogProblem, CatalogTargetResult]]] =
      val request: Request[F] = Request[F](Method.GET, modUri(queryUri))
      httpClient
        .stream(request)
        .flatMap: response =>
          // An error page must fail so it cannot win the race against a healthy endpoint
          if response.status.isSuccess then
            response.body
              .through(fs2.text.utf8.decode)
              .through(CatalogSearch.siderealTargets[F](CatalogAdapter.Simbad(sedMatcher)))
          else
            fs2.Stream.raiseError[F]:
              new RuntimeException(
                s"Simbad ${queryUri.host.foldMap(_.renderString)} replied ${response.status}"
              )
        .compile
        .toList

    private def buildSearchUri(
      base:       Uri,
      term:       NonEmptyString,
      wildcard:   Boolean,
      maxResults: Option[Int]
    ): Uri =
      val uri = base
        .withQueryParam("output.format", "VOTable")
        .withQueryParam("Ident", term.value)

      val withMax = maxResults.fold(uri)(max => uri.withQueryParam("output.max", max.toString))
      if (wildcard) withMax.withQueryParam("NbIdent", "wild")
      else withMax

  def noop[F[_]: Applicative]: SimbadClient[F] = new SimbadClient[F]:
    def search(name: NonEmptyString): F[EitherNec[CatalogProblem, CatalogTargetResult]] =
      CatalogProblem.GenericError(s"No results for $name").leftNec.pure[F]

    def search(
      term:       NonEmptyString,
      wildcard:   Boolean,
      maxResults: Option[Int]
    ): F[List[CatalogTargetResult]] =
      List.empty.pure[F]
