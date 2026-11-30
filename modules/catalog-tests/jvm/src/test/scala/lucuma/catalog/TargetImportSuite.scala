// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.catalog.csv

import cats.effect.*
import cats.syntax.all.*
import fs2.*
import fs2.io.file.Files
import fs2.io.file.Path
import lucuma.catalog.clients.SimbadClient
import lucuma.catalog.simbad.SEDDataLoader
import lucuma.catalog.simbad.SEDMatcher
import lucuma.core.enums.Band
import lucuma.core.math.BrightnessValue
import lucuma.core.math.Epoch
import lucuma.core.math.Parallax
import lucuma.core.math.ProperMotion
import lucuma.core.math.RadialVelocity
import lucuma.core.model.SourceProfile
import lucuma.core.model.SpectralDefinition
import lucuma.core.model.Target
import lucuma.core.util.RetryFlakyTests
import munit.CatsEffectSuite
import org.http4s.jdkhttpclient.JdkHttpClient
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.noop.NoOpFactory
import org.typelevel.otel4s.trace.Tracer.Implicits.noop

class TargetImportSuite extends CatsEffectSuite with RetryFlakyTests:

  given LoggerFactory[IO] = NoOpFactory[IO]

  test("parallax-rv-v") {
    val xmlFile = "/targets_pv.csv"
    val file    = getClass().getResource(xmlFile)
    Resource.unit[IO].use { _ =>
      Files[IO]
        .readAll(Path(file.getPath()))
        .through(text.utf8.decode)
        .through(TargetImport.csv2targets)
        .compile
        .toList
        // .flatTap(x => IO(pprint.pprintln(x)))
        .map { l =>
          assertEquals(l.length, 4)
          // parallax
          assertEquals(
            l.count {
              case Right(Target.Sidereal(tracking = s)) =>
                s.parallax.exists(_ === Parallax.fromMicroarcseconds(1000))
              case _                                    => false
            },
            1
          )
          // plain rv
          assertEquals(
            l.count {
              case Right(Target.Sidereal(tracking = s)) =>
                s.radialVelocity === RadialVelocity.kilometerspersecond.getOption(1)
              case _                                    => false
            },
            1
          )
          // z converted to rv
          assertEquals(
            l.count {
              case Right(Target.Sidereal(tracking = s)) =>
                s.radialVelocity === RadialVelocity.fromMetersPerSecond.getOption(179875474.8)
              case _                                    => false
            },
            1
          )
          // rv overrides z
          assertEquals(
            l.count {
              case Right(Target.Sidereal(tracking = s)) =>
                s.radialVelocity === RadialVelocity.kilometerspersecond.getOption(2)
              case _                                    => false
            },
            1
          )
        }
    }
  }

  test("Another test case") {
    val xmlFile = "/another_test.csv"
    val file    = getClass().getResource(xmlFile)
    Resource.unit[IO].use { _ =>
      Files[IO]
        .readAll(Path(file.getPath()))
        .through(text.utf8.decode)
        .through(TargetImport.csv2targets)
        .compile
        .toList
        // .flatTap(x => IO(pprint.pprintln(x)))
        .map { l =>
          assertEquals(l.length, 2)
          assertEquals(
            l.count {
              case Right(Target.Sidereal(tracking = s)) if s.epoch.epochYear === 2015.5 =>
                true
              case _                                                                    => false
            },
            1
          )
        }
    }
  }

  test("parse sample pit file") {
    val xmlFile = "/PIT_sidereal.csv"
    val file    = getClass().getResource(xmlFile)
    Resource.unit[IO].use { _ =>
      Files[IO]
        .readAll(Path(file.getPath()))
        .through(text.utf8.decode)
        .through(TargetImport.csv2targets)
        .compile
        .toList
        // .flatTap(x => IO(pprint.pprintln(x)))
        .map { l =>
          assertEquals(l.length, 7)
          assertEquals(l.count {
                         case Right(Target.Sidereal(sourceProfile = SourceProfile.Uniform(_))) =>
                           true
                         case _                                                                =>
                           false
                       },
                       2
          )
          // No SED column exists in the CSV format, so imported targets must have no SED,
          // for uniform as well as for point sources.
          assertEquals(l.count(_.exists(Target.unnormalizedSED.getOption(_).flatten.isDefined)), 0)
        }
    }
  }

  test("parse file with no brightness units") {
    val xmlFile = "/assign_units_sidereal.csv"
    val file    = getClass().getResource(xmlFile)
    Resource.unit[IO].use { _ =>
      Files[IO]
        .readAll(Path(file.getPath()))
        .through(text.utf8.decode)
        .through(TargetImport.csv2targets)
        .compile
        .toList
        // .flatTap(x => IO(pprint.pprintln(x)))
        .map { l =>
          assertEquals(l.length, 2)
          assertEquals(
            l.count {
              case Right(
                    Target.Sidereal(
                      sourceProfile = SourceProfile.Point(SpectralDefinition.BandNormalized(_, m))
                    )
                  ) if (m.count { case (_, m) =>
                    m.units.serialized === "VEGA_MAGNITUDE"
                  }) === 1 =>
                true
              case _ => false
            },
            1
          )
          assertEquals(
            l.count {
              case Right(
                    Target.Sidereal(
                      sourceProfile = SourceProfile.Point(SpectralDefinition.BandNormalized(_, m))
                    )
                  ) if (m.count { case (_, m) =>
                    m.units.serialized === "AB_MAGNITUDE"
                  }) === 1 =>
                true
              case _ => false
            },
            1
          )
        }
    }
  }

  test("parse sample pit file with mixed units") {
    val xmlFile = "/PIT_sidereal_mixed_units.csv"
    val file    = getClass().getResource(xmlFile)
    Resource.unit[IO].use { _ =>
      Files[IO]
        .readAll(Path(file.getPath()))
        .through(text.utf8.decode)
        .through(TargetImport.csv2targets)
        .compile
        .toList
        // .flatTap(x => IO(pprint.pprintln(x)))
        .map { l =>
          assertEquals(l.length, 1)
          assertEquals(l.count {
                         case Left(_) => true
                         case _       => false
                       },
                       1
          )
        }
    }
  }

  test("parse stars sample file") {
    val xmlFile = "/stars.csv"
    val file    = getClass().getResource(xmlFile)
    Resource.unit[IO].use { _ =>
      Files[IO]
        .readAll(Path(file.getPath()))
        .through(text.utf8.decode)
        .through(TargetImport.csv2targets)
        .compile
        .toList
        // .flatTap(x => IO(pprint.pprintln(x)))
        .map { l =>
          assertEquals(l.length, 20)
          assertEquals(l.count(_.isRight), 20)
        }
    }
  }

  test("parse stars with pm file") {
    val xmlFile = "/stars_pm.csv"
    val file    = getClass().getResource(xmlFile)
    Resource.unit[IO].use { _ =>
      Files[IO]
        .readAll(Path(file.getPath()))
        .through(text.utf8.decode)
        .through(TargetImport.csv2targets)
        .compile
        .toList
        // .flatTap(x => IO(pprint.pprintln(x)))
        .map { l =>
          assertEquals(l.length, 19)
          assertEquals(l.count(_.isRight), 19)
          assertEquals(l.count(_.exists(_.tracking.properMotion.exists(_ != ProperMotion.Zero))), 4)
        }
    }
  }

  test("parse stars with pm and epoch file") {
    val xmlFile = "/stars_pm_epoch.csv"
    val file    = getClass().getResource(xmlFile)
    Resource.unit[IO].use { _ =>
      Files[IO]
        .readAll(Path(file.getPath()))
        .through(text.utf8.decode)
        .through(TargetImport.csv2targets)
        .compile
        .toList
        // .flatTap(x => IO(pprint.pprintln(x)))
        .map { l =>
          assertEquals(l.length, 20)
          assertEquals(l.count(_.isRight), 19)
          assertEquals(l.count(_.exists(_.tracking.properMotion.exists(_ != ProperMotion.Zero))), 4)
          assertEquals(l.count(_.exists(_.tracking.epoch =!= Epoch.J2000)), 7)
          assertEquals(l.count(_.isLeft), 1)
          assertEquals(
            l.find(_.isLeft).map(_.leftMap(_.toList)),
            List(
              ImportProblem.CsvParsingError("Invalid epoch value 'J123' in line 18", 18L.some)
            ).asLeft.some
          )
        }
    }
  }

  test("parse stars sample file with errors") {
    val xmlFile = "/stars_with_errors.csv"
    val file    = getClass().getResource(xmlFile)
    Resource.unit[IO].use { _ =>
      Files[IO]
        .readAll(Path(file.getPath()))
        .through(text.utf8.decode)
        .through(TargetImport.csv2targets)
        .compile
        .toList
        .map { l =>
          assertEquals(l.length, 20)
          assertEquals(l.count(_.isRight), 19)
          assertEquals(l.count(_.isLeft), 1)
          assertEquals(
            l.find(_.isLeft).map(_.leftMap(_.toList)),
            List(
              ImportProblem.CsvParsingError("Invalid RA value 'a' in line 21", 21L.some)
            ).asLeft.some
          )
        }
    }
  }

  test("parse stars random file") {
    val xmlFile = "/random.csv"
    val file    = getClass().getResource(xmlFile)
    Resource.unit[IO].use { _ =>
      Files[IO]
        .readAll(Path(file.getPath()))
        .through(text.utf8.decode)
        .through(TargetImport.csv2targets)
        .compile
        .toList
        .map { l =>
          assertEquals(l.length, 1000)
          assertEquals(l.count(_.isRight), 1000)
        }
    }
  }

  test("parse names file with lookup".flaky) {
    val xmlFile = "/target_names.csv"
    val file    = getClass().getResource(xmlFile)
    JdkHttpClient
      .simple[IO]
      .use { client =>
        for
          sedConfig   <- SEDDataLoader.load[IO]
          simbadClient = SimbadClient.build(client, SEDMatcher.fromConfig(sedConfig))
          result      <- Files[IO]
                           .readAll(Path(file.getPath()))
                           .through(text.utf8.decode)
                           .through(TargetImport.csv2targetsAndLookup(simbadClient))
                           .compile
                           .toList
        yield
          assertEquals(result.length, 7)
          assertEquals(result.count(_.isRight), 4)
          assertEquals(result.count(_.isLeft), 3)
      }
  }

  test("parse sample pit file with spaces") {
    val xmlFile = "/targets_test_case.csv"
    val file    = getClass().getResource(xmlFile)
    Resource.unit[IO].use { _ =>
      Files[IO]
        .readAll(Path(file.getPath()))
        .through(text.utf8.decode)
        .through(TargetImport.csv2targets)
        .compile
        .toList
        // .flatTap(x => IO(pprint.pprintln(x)))
        .map { l =>
          assertEquals(l.length, 1)
          assertEquals(
            l.head.toOption
              .flatMap(t => Target.integratedBrightnessIn(Band.V).headOption(t))
              .map(_.value),
            BrightnessValue.unsafeFrom(10).some
          )
        }
    }
  }

  test("test case with no pmRA") {
    val xmlFile = "/import_test_2.csv"
    val file    = getClass().getResource(xmlFile)
    Resource.unit[IO].use { _ =>
      Files[IO]
        .readAll(Path(file.getPath()))
        .through(text.utf8.decode)
        .through(TargetImport.csv2targets)
        .compile
        .toList
        // .flatTap(x => IO(pprint.pprintln(x)))
        .map { l =>
          assertEquals(l.length, 2)
          assertEquals(
            l.count {
              case Right(Target.Sidereal(tracking = s)) =>
                s.properMotion.exists(_ === ProperMotion.Zero)
              case _                                    => false
            },
            1
          )
        }
    }
  }

  test("motion parameters default to zero when not provided") {
    val csvContent = """Name,RAJ2000,DecJ2000
                       |Test Target 1,12:34:56.78,-12:34:56.7
                       |Test Target 2,01:23:45.67,+89:12:34.5""".stripMargin

    Stream
      .emit(csvContent)
      .through(TargetImport.csv2targets[IO])
      .compile
      .toList
      .map { l =>
        assertEquals(l.length, 2)
        assertEquals(l.count(_.isRight), 2)

        l.foreach {
          case Right(Target.Sidereal(tracking = s)) =>
            // All motion parameters should default to zero
            assertEquals(s.properMotion, Some(ProperMotion.Zero))
            assertEquals(s.radialVelocity, Some(RadialVelocity.Zero))
            assertEquals(s.parallax, Some(Parallax.Zero))
          case _                                    => fail("Expected successful target import")
        }
      }
  }

  test("no SED is assigned when the CSV does not specify one") {
    val xmlFile = "/galaxies_surface_sidereal.csv"
    val file    = getClass().getResource(xmlFile)
    Resource.unit[IO].use { _ =>
      Files[IO]
        .readAll(Path(file.getPath()))
        .through(text.utf8.decode)
        .through(TargetImport.csv2targets)
        .compile
        .toList
        .map { l =>
          assertEquals(l.length, 9)
          assertEquals(l.count(_.isRight), 9)

          // Surface brightness units select a uniform profile, integrated units a point one.
          val (uniform, point) = l.collect { case Right(t) => t }.partition { t =>
            SourceProfile.uniform.getOption(t.sourceProfile).isDefined
          }
          assertEquals(uniform.map(_.name.value).sorted,
                       List("A0136-0801", "IC 1528", "NGC 253", "NGC 5746", "UGC 29", "UGC 89")
          )
          assertEquals(point.map(_.name.value).sorted,
                       List("Markarian 132", "Markarian 573", "Mayall II")
          )

          // None of them carry an SED, since the file specifies none.
          l.foreach {
            case Right(t) =>
              assertEquals(Target.unnormalizedSED.getOption(t).flatten, None, clue = t.name.value)
            case Left(e)  => fail(s"Expected successful target import, got $e")
          }
        }
    }
  }
