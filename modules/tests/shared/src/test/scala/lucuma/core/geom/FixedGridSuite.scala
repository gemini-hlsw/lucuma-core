// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.geom

import lucuma.core.enums.FixedGridShape
import lucuma.core.geom.arb.ArbOffsetGenerator.*
import lucuma.core.math.Offset
import munit.ScalaCheckSuite
import org.scalacheck.Prop.*

class FixedGridSuite extends ScalaCheckSuite:

  test("length is the ring, plus one with the center"):
    forAll(genFixedGridOffsetGenerator): g =>
      val ring = g.shape match
        case FixedGridShape.TwoByTwo | FixedGridShape.TwoByTwoCenter => 4
        case FixedGridShape.ThreeByThree                             => 8
      assertEquals(g.positions.length, ring + (if g.shape.centered then 1 else 0))

  test("center comes first when included"):
    forAll(genFixedGridOffsetGenerator): g =>
      if g.shape.centered then assertEquals(g.positions.head, g.center)

  test("each ring move, including the wrap, is one step along one axis"):
    forAll(genFixedGridOffsetGenerator): g =>
      val ring  = if g.shape.centered then g.positions.tail else g.positions.toList
      val moves = Set(
        Offset(Offset.P(g.stepP), Offset.Q.Zero),
        Offset(-Offset.P(g.stepP), Offset.Q.Zero),
        Offset(Offset.P.Zero, Offset.Q(g.stepQ)),
        Offset(Offset.P.Zero, -Offset.Q(g.stepQ))
      )
      ring.zip(ring.drop(1) :+ ring.head).foreach: (a, b) =>
        assert(moves.contains(b - a), s"$a -> $b")
