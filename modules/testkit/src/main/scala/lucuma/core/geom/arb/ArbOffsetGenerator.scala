// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.geom
package arb

import lucuma.core.enums.FixedGridOrder
import lucuma.core.enums.RandomOffsetShape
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
      shape  <- arbitrary[RandomOffsetShape]
    yield OffsetGenerator.Random(size, center, shape)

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

  // Mostly small grids: a large one in even order is slow to lay out.
  val genFixedGridSize: Gen[OffsetGenerator.FixedGrid.Size] =
    Gen.frequency(9 -> Gen.choose(1, 8), 1 -> Gen.choose(1, 100)).map(OffsetGenerator.FixedGrid.Size.unsafeFrom)

  val genFixedGridOffsetGenerator: Gen[OffsetGenerator.FixedGrid] =
    for
      rows      <- genFixedGridSize
      columns   <- genFixedGridSize
      stepP     <- arbitrary[Angle]
      stepQ     <- arbitrary[Angle]
      center    <- arbitrary[Offset]
      addCenter <- arbitrary[Boolean]
      order     <- arbitrary[FixedGridOrder]
    yield OffsetGenerator.FixedGrid(rows, columns, stepP, stepQ, center, addCenter, order)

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
    Cogen[(Angle, Offset, RandomOffsetShape)].contramap(r => (r.size, r.center, r.shape))

  given Cogen[OffsetGenerator.Spiral] =
    Cogen[(Angle, Offset)].contramap(r => (r.size, r.center))

  given Cogen[OffsetGenerator.Uniform] =
    Cogen[(Offset, Offset)].contramap(r => (r.cornerA, r.cornerB))

  given Cogen[OffsetGenerator.FixedGrid] =
    Cogen[(Int, Int, Angle, Angle, Offset, Boolean, FixedGridOrder)].contramap(g =>
      (g.rows.value, g.columns.value, g.stepP, g.stepQ, g.center, g.addCenter, g.order)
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
      case r @ OffsetGenerator.Random(_, _, _) => Left(r)
      case s @ OffsetGenerator.Spiral(_, _)    => Right(Left(s))
      case u @ OffsetGenerator.Uniform(_, _)   => Right(Right(Left(u)))
      case g: OffsetGenerator.FixedGrid        => Right(Right(Right(g)))


object ArbOffsetGenerator extends ArbOffsetGenerator
