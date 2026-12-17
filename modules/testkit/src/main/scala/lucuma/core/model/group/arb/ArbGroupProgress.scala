// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.group
package arb

import cats.data.NonEmptyList
import eu.timepit.refined.scalacheck.all.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.GroupStatus
import lucuma.core.util.arb.ArbEnumerated
import org.scalacheck.Arbitrary
import org.scalacheck.Arbitrary.*
import org.scalacheck.Cogen
import org.scalacheck.Gen

import GroupProgress.*

trait ArbGroupProgress:
  import ArbEnumerated.given
  import ArbGroupConstraintViolation.given
  import ArbGroupConstraintWaiver.given
  import ArbGroupWindow.given

  private val genViolations: Gen[NonEmptyList[GroupConstraintViolation]] =
    for
      v  <- arbitrary[GroupConstraintViolation]
      vs <- Gen.listOfN(2, arbitrary[GroupConstraintViolation])
    yield NonEmptyList(v, vs)

  private val genWaived: Gen[List[GroupConstraintWaiver]] =
    Gen.listOfN(2, arbitrary[GroupConstraintWaiver]).flatMap(Gen.someOf(_)).map(_.toList)

  private val genPermitted: Gen[List[GroupConstraintViolation.Waivable]] =
    Gen.listOfN(2, arbitrary[GroupConstraintViolation.Waivable]).flatMap(Gen.someOf(_)).map(_.toList)

  given Arbitrary[GroupProgress] =
    Arbitrary:
      for
        c  <- arbitrary[NonNegInt]
        r  <- arbitrary[PosInt]
        w  <- arbitrary[Option[GroupWindow]]
        vs <- genViolations
        ws <- genWaived
        ps <- genPermitted
        p  <- Gen.oneOf(
                Empty(ws),
                Pending(r),
                Ongoing(c, r, w, ws, ps),
                Complete(c, r, ws, ps),
                Unschedulable(c, r, vs, ws, ps)
              )
      yield p

  given Cogen[GroupProgress] =
    Cogen[(
      GroupStatus,
      Int,
      Int,
      Option[GroupWindow],
      List[GroupConstraintViolation],
      List[GroupConstraintWaiver],
      List[GroupConstraintViolation.Waivable]
    )].contramap:
      case Empty(ws)                       => (GroupStatus.Empty, 0, 0, None, Nil, ws, Nil)
      case Pending(r)                      => (GroupStatus.Pending, 0, r.value, None, Nil, Nil, Nil)
      case Ongoing(c, r, w, ws, ps)        => (GroupStatus.Ongoing, c.value, r.value, w, Nil, ws, ps)
      case Complete(c, r, ws, ps)          => (GroupStatus.Complete, c.value, r.value, None, Nil, ws, ps)
      case Unschedulable(c, r, vs, ws, ps) => (GroupStatus.Unschedulable, c.value, r.value, None, vs.toList, ws, ps)

object ArbGroupProgress extends ArbGroupProgress
