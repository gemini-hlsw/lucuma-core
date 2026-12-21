// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.group
package arb

import eu.timepit.refined.scalacheck.numeric.*
import eu.timepit.refined.types.numeric.PosShort
import org.scalacheck.Arbitrary
import org.scalacheck.Arbitrary.*
import org.scalacheck.Cogen
import org.scalacheck.Gen

trait ArbGroupConstraints:
  import ArbGroupTiming.given

  given Arbitrary[GroupConstraints.And] =
    Arbitrary:
      for
        o <- arbitrary[Boolean]
        t <- arbitrary[GroupTiming]
      yield GroupConstraints.And(o, t)

  given Arbitrary[GroupConstraints.Or] =
    Arbitrary(arbitrary[PosShort].map(GroupConstraints.Or(_)))

  given Arbitrary[GroupConstraints] =
    Arbitrary(Gen.oneOf(arbitrary[GroupConstraints.And], arbitrary[GroupConstraints.Or]))

  given Cogen[GroupConstraints.And] =
    Cogen[(Boolean, GroupTiming)].contramap(a => (a.ordered, a.timing))

  given Cogen[GroupConstraints.Or] =
    Cogen[Short].contramap(_.minimumRequired.value)

  given Cogen[GroupConstraints] =
    Cogen[Either[GroupConstraints.And, GroupConstraints.Or]].contramap:
      case a: GroupConstraints.And => Left(a)
      case o: GroupConstraints.Or  => Right(o)

object ArbGroupConstraints extends ArbGroupConstraints
