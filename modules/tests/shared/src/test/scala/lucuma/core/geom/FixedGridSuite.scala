// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.geom

import cats.syntax.eq.*
import lucuma.core.enums.FixedGridOrder
import lucuma.core.geom.OffsetGenerator.FixedGrid
import lucuma.core.geom.arb.ArbOffsetGenerator.*
import lucuma.core.math.Offset
import lucuma.core.math.syntax.int.*
import lucuma.core.util.arb.ArbEnumerated.given
import munit.ScalaCheckSuite
import org.scalacheck.Arbitrary.arbitrary
import org.scalacheck.Gen
import org.scalacheck.Prop.*

class FixedGridSuite extends ScalaCheckSuite:

  // Steps that differ and are not zero, so no two cells share a position.
  val genGrid: Gen[FixedGrid] =
    genFixedGridOffsetGenerator.map:
      FixedGrid.stepP.replace(3.arcsec).andThen(FixedGrid.stepQ.replace(2.arcsec))

  def in(order: FixedGridOrder): Gen[FixedGrid] =
    genGrid.map(FixedGrid.order.replace(order))

  def holdsCenter(g: FixedGrid): Boolean =
    g.rows.value % 2 === 1 && g.columns.value % 2 === 1

  def cells(g: FixedGrid): List[Offset] =
    if g.addCenter then g.positions.tail else g.positions.toList

  // Moves between cells that are not one step along one axis.
  def jumps(g: FixedGrid): Int =
    val moves = Set(
      Offset(Offset.P(g.stepP), Offset.Q.Zero),
      Offset(-Offset.P(g.stepP), Offset.Q.Zero),
      Offset(Offset.P.Zero, Offset.Q(g.stepQ)),
      Offset(Offset.P.Zero, -Offset.Q(g.stepQ))
    )
    cells(g).zip(cells(g).drop(1)).count((a, b) => !moves.contains(b - a))

  test("every cell once, plus the added center"):
    forAll(genGrid): g =>
      val n = g.rows.value * g.columns.value + (if g.addCenter then 1 else 0)
      assertEquals(g.positions.length, n)
      assertEquals(g.positions.toList.distinct.length, n)

  test("an added center comes first"):
    forAll(genGrid): g =>
      if g.addCenter then assertEquals(g.positions.head, g.center)

  test("the center is never added to a grid that holds it"):
    forAll(genGrid, genFixedGridSize, genFixedGridSize): (g, rows, columns) =>
      val added  = FixedGrid.addCenter.replace(true)(g)
      val edited = FixedGrid.rows.replace(rows).andThen(FixedGrid.columns.replace(columns))(added)
      assertEquals(added.addCenter, !holdsCenter(g))
      assert(!(edited.addCenter && holdsCenter(edited)))

  test("rings: every move within a ring is one step"):
    forAll(in(FixedGridOrder.Rings)): g =>
      val rings = ((g.rows.value min g.columns.value) + 1) / 2
      assertEquals(jumps(g), rings - 1)

  test("serpentine: every move is one step"):
    forAll(in(FixedGridOrder.Serpentine)): g =>
      assertEquals(jumps(g), 0)

  test("every order takes the same positions"):
    forAll(genGrid, arbitrary[FixedGridOrder]): (g, order) =>
      val rings = FixedGrid.order.replace(FixedGridOrder.Rings)(g).positions.toList
      val other = FixedGrid.order.replace(order)(g).positions.toList
      assertEquals(other.toSet, rings.toSet)

  test("even starts where rings starts"):
    forAll(in(FixedGridOrder.Even)): g =>
      assertEquals(g.positions.head, FixedGrid.order.replace(FixedGridOrder.Rings)(g).positions.head)
