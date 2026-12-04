// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.geom
package arb

import lucuma.core.enums.FixedGridShape
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.math.arb.*
import lucuma.core.util.arb.ArbEnumerated.given
import org.scalacheck.*
import org.scalacheck.Arbitrary.*

trait ArbOffsetGenerator:
  import ArbAngle.given
  import ArbOffset.given

  val genRandomOffsetGenerator: Gen[OffsetGenerator.Random] =
    for 
      size   <- arbitrary[Angle]
      center <- arbitrary[Offset]
    yield OffsetGenerator.Random(size, center)

  val genSpiralOffsetGenerator: Gen[OffsetGenerator.Spiral] =
    for 
      size   <- arbitrary[Angle]
      center <- arbitrary[Offset]
    yield OffsetGenerator.Spiral(size, center)

  val genUniformOffsetGenerator: Gen[OffsetGenerator.Uniform] =
    for
      cornerA <- arbitrary[Offset]
      cornerB <- arbitrary[Offset]
    yield OffsetGenerator.Uniform(cornerA, cornerB)

  val genFixedGridOffsetGenerator: Gen[OffsetGenerator.FixedGrid] =
    for
      shape         <- arbitrary[FixedGridShape]
      stepP         <- arbitrary[Angle]
      stepQ         <- arbitrary[Angle]
      center        <- arbitrary[Offset]
      includeCenter <- arbitrary[Boolean]
    yield OffsetGenerator.FixedGrid(shape, stepP, stepQ, center, includeCenter)

  val genOffsetGenerator: Gen[OffsetGenerator] =
    Gen.oneOf(
      genRandomOffsetGenerator,
      genSpiralOffsetGenerator,
      genUniformOffsetGenerator,
      genFixedGridOffsetGenerator
    )

  given Arbitrary[OffsetGenerator] =
    Arbitrary(genOffsetGenerator)

  given Cogen[OffsetGenerator.Random] =
    Cogen[(Angle, Offset)].contramap(r => (r.size, r.center))

  given Cogen[OffsetGenerator.Spiral] =
    Cogen[(Angle, Offset)].contramap(r => (r.size, r.center))

  given Cogen[OffsetGenerator.Uniform] =
    Cogen[(Offset, Offset)].contramap(r => (r.cornerA, r.cornerB))

  given Cogen[OffsetGenerator.FixedGrid] =
    Cogen[(FixedGridShape, Angle, Angle, Offset, Boolean)].contramap(g =>
      (g.shape, g.stepP, g.stepQ, g.center, g.includeCenter)
    )

  given Cogen[OffsetGenerator] =
    Cogen[
      Either[
        OffsetGenerator.Random,
        Either[
          OffsetGenerator.Spiral,
          Either[
            OffsetGenerator.Uniform,
            OffsetGenerator.FixedGrid
          ]
        ]
      ]
    ].contramap:
      case r @ OffsetGenerator.Random(_, _)  => Left(r)
      case s @ OffsetGenerator.Spiral(_, _)  => Right(Left(s))
      case u @ OffsetGenerator.Uniform(_, _) => Right(Right(Left(u)))
      case g: OffsetGenerator.FixedGrid      => Right(Right(Right(g)))


object ArbOffsetGenerator extends ArbOffsetGenerator