// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.catalog.clients

import cats.data.NonEmptyChain
import cats.effect.*
import cats.effect.testkit.TestControl
import cats.syntax.all.*
import eu.timepit.refined.types.string.NonEmptyString
import fs2.io.readClassLoaderResource
import lucuma.catalog.SEDMatcherFixture
import munit.CatsEffectSuite
import org.http4s.Response
import org.http4s.Status
import org.http4s.Uri
import org.http4s.client.Client
import org.http4s.syntax.literals.*
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.noop.NoOpFactory
import org.typelevel.otel4s.trace.Tracer.Implicits.noop

import scala.concurrent.duration.*

class SimbadClientSuite extends CatsEffectSuite with SEDMatcherFixture:

  given LoggerFactory[IO] = NoOpFactory[IO]

  override def munitFixtures = List(sedFixture)

  val MirrorA: Uri = uri"http://a.test/simbad/sim-id"
  val MirrorB: Uri = uri"http://b.test/simbad/sim-id"

  val Vega: NonEmptyString = NonEmptyString.unsafeFrom("Vega")

  val vegaXml: IO[String] =
    readClassLoaderResource[IO]("simbad-vega.xml", 8192)
      .through(fs2.text.utf8.decode)
      .compile
      .string

  def reply(status: Status, body: String): IO[Response[IO]] =
    Response[IO](status).withEntity(body).pure[IO]

  // One reply per mirror, keyed by host
  def simbad(replies: (Uri, IO[Response[IO]])*): SimbadClient[IO] =
    val byHost     = replies.map((uri, r) => uri.host -> r).toMap
    val httpClient = Client[IO](req => Resource.eval(byHost(req.uri.host)))
    SimbadClient.build[IO](
      httpClient,
      sedMatcher,
      endpoints = NonEmptyChain.fromSeq(replies.map(_._1)).get
    )

  test("an error status does not win the race against a slower good mirror"):
    TestControl
      .executeEmbed:
        vegaXml.flatMap: xml =>
          simbad(
            MirrorA -> reply(Status.NotFound, "<VOTABLE></VOTABLE>"),
            MirrorB -> (IO.sleep(1.second) *> reply(Status.Ok, xml))
          ).search(Vega)
      .map: result =>
        assert(result.isRight, result)

  test("a hanging mirror is abandoned after the timeout"):
    TestControl
      .executeEmbed:
        simbad(
          MirrorA -> IO.never,
          MirrorB -> reply(Status.GatewayTimeout, "")
        ).search(Vega).timed
      .map: (elapsed, result) =>
        assert(result.isLeft, result)
        assertEquals(elapsed, SimbadClient.DefaultTimeout)

  test("an exact search reports a failure of every mirror as a problem"):
    TestControl
      .executeEmbed:
        simbad(
          MirrorA -> reply(Status.NotFound, ""),
          MirrorB -> IO.raiseError(new RuntimeException("connection refused"))
        ).search(Vega)
      .map: result =>
        assert(result.isLeft, result)

  test("a wildcard search fails when every mirror fails"):
    TestControl
      .executeEmbed:
        simbad(
          MirrorA -> reply(Status.NotFound, ""),
          MirrorB -> reply(Status.GatewayTimeout, "")
        ).search(Vega, wildcard = true, maxResults = None).attempt
      .map: result =>
        assert(result.isLeft, result)

  test("a hanging mirror does not delay a good one"):
    TestControl
      .executeEmbed:
        vegaXml.flatMap: xml =>
          simbad(
            MirrorA -> IO.never,
            MirrorB -> (IO.sleep(1.second) *> reply(Status.Ok, xml))
          ).search(Vega).timed
      .map: (elapsed, result) =>
        assert(result.isRight, result)
        assertEquals(elapsed, 1.second)
