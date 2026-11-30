// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.catalog.clients

import cats.Applicative
import cats.data.EitherNec
import cats.effect.*
import cats.syntax.all.*
import eu.timepit.refined.types.string.NonEmptyString
import fs2.Stream
import fs2.io.readClassLoaderResource
import fs2.text
import lucuma.catalog.CatalogTargetResult
import lucuma.catalog.simbad.SEDMatcher
import lucuma.catalog.votable.CatalogProblem
import lucuma.core.model.Target
import org.http4s.*
import org.http4s.client.Client
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.noop.NoOpFactory
import org.typelevel.otel4s.trace.Tracer.Implicits.noop

import scala.xml.Node
import scala.xml.Utility

object SimbadClientMock:

  private given [F[_]: Applicative] => LoggerFactory[F] = NoOpFactory[F]

  /**
   * Create a mock SimbadClient that returns VOTable XML responses.
   */
  def mockSimbadClient[F[_]: Temporal](
    voTableXml: Stream[F, String],
    sedMatcher: SEDMatcher
  ): SimbadClient[F] =
    val mockHttpClient = Client[F]: _ =>
      Resource.pure(Response(Status.Ok).withEntity(voTableXml))

    SimbadClient.build[F](mockHttpClient, sedMatcher)

  /**
   * Mock SimbadClient that reads XML.
   */
  def fromXML[F[_]: Temporal](xml: Node, sedMatcher: SEDMatcher): SimbadClient[F] =
    mockSimbadClient(Stream.emit(Utility.trim(xml).toString), sedMatcher)

  /**
   * Mock SimbadClient that reads a String.
   */
  def fromString[F[_]: Temporal](content: String, sedMatcher: SEDMatcher): SimbadClient[F] =
    mockSimbadClient(Stream.emit(content), sedMatcher)

  /**
   * Mock SimbadClient that reads VOTable XML from a resource file.
   */
  def fromResource[F[_]: Async](resource: String, sedMatcher: SEDMatcher): SimbadClient[F] =
    mockSimbadClient(readClassLoaderResource[F](resource, 8192).through(text.utf8.decode),
                     sedMatcher
    )

  /**
   * Mock SimbadClient with empty results.
   */
  def empty[F[_]: Applicative]: SimbadClient[F] = SimbadClient.noop

  /**
   * Mock SimbadClient that returns a single result.
   */
  def withSingleResult[F[_]: Applicative](result: CatalogTargetResult): SimbadClient[F] =
    new SimbadClient[F]:
      def search(name: NonEmptyString): F[EitherNec[CatalogProblem, CatalogTargetResult]] =
        result.rightNec.pure[F]

      def search(
        term:       NonEmptyString,
        wildcard:   Boolean,
        maxResults: Option[Int]
      ): F[List[CatalogTargetResult]] =
        List(result).pure[F]

  def withSingleTarget[F[_]: Applicative](target: Target.Sidereal): SimbadClient[F] =
    withSingleResult(CatalogTargetResult(target, None))
