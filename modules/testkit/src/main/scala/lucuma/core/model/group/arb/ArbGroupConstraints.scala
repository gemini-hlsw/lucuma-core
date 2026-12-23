// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.group
package arb

import eu.timepit.refined.scalacheck.numeric.*
import eu.timepit.refined.types.numeric.PosShort
import lucuma.core.util.TimeSpan
import lucuma.core.util.arb.ArbTimeSpan
import org.scalacheck.Arbitrary
import org.scalacheck.Arbitrary.*
import org.scalacheck.Cogen
import org.scalacheck.Gen

trait ArbGroupConstraints:
  import ArbTimeSpan.given

  given Arbitrary[GroupConstraints.And] =
    Arbitrary:
      for
        o  <- arbitrary[Boolean]
        mi <- arbitrary[Option[TimeSpan]]
        ma <- arbitrary[Option[TimeSpan]]
        s  <- arbitrary[Boolean]
        sn <- arbitrary[Boolean]
        mn <- arbitrary[Option[PosShort]]
        mx <- arbitrary[Option[PosShort]]
      yield GroupConstraints.And(o, mi, ma, s, sn, mn, mx)

  given Arbitrary[GroupConstraints.Or] =
    Arbitrary(arbitrary[PosShort].map(GroupConstraints.Or(_)))

  given Arbitrary[GroupConstraints] =
    Arbitrary(Gen.oneOf(arbitrary[GroupConstraints.And], arbitrary[GroupConstraints.Or]))

  given Cogen[GroupConstraints.And] =
    Cogen[(Boolean, Option[TimeSpan], Option[TimeSpan], Boolean, Boolean, Option[Short], Option[Short])].contramap: a =>
      (a.ordered, a.minimumInterval, a.maximumInterval, a.strictIntervals, a.sameNight, a.minimumObservationsPerNight.map(_.value), a.maximumObservationsPerNight.map(_.value))

  given Cogen[GroupConstraints.Or] =
    Cogen[Short].contramap(_.minimumRequired.value)

  given Cogen[GroupConstraints] =
    Cogen[Either[GroupConstraints.And, GroupConstraints.Or]].contramap:
      case a: GroupConstraints.And => Left(a)
      case o: GroupConstraints.Or  => Right(o)

object ArbGroupConstraints extends ArbGroupConstraints
