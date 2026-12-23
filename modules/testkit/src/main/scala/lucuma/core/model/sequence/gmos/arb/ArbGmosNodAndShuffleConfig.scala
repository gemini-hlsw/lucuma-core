// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.sequence.gmos
package arb

import eu.timepit.refined.scalacheck.numeric.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.UseElectronicOffsetting
import lucuma.core.math.arb.ArbRefined
import lucuma.core.model.sequence.TelescopeConfigSpec
import lucuma.core.model.sequence.arb.ArbTelescopeConfigSpec
import lucuma.core.util.TimeSpan
import lucuma.core.util.arb.ArbTimeSpan
import org.scalacheck.*
import org.scalacheck.Arbitrary.arbitrary

trait ArbGmosNodAndShuffleConfig:
  import ArbRefined.given
  import ArbTelescopeConfigSpec.given
  import ArbTimeSpan.given

  given Arbitrary[GmosNodAndShuffleConfig] =
    Arbitrary:
      for
        telescopeConfigA        <- arbitrary[Option[TelescopeConfigSpec]]
        telescopeConfigB        <- arbitrary[Option[TelescopeConfigSpec]]
        useElectronicOffsetting <- arbitrary[Option[Boolean]].map(_.map(UseElectronicOffsetting(_)))
        shuffleOffset           <- arbitrary[Option[PosInt]]
        timePerPosition         <- arbitrary[Option[TimeSpan]]
        shuffleCycles           <- arbitrary[Option[PosInt]]
      yield GmosNodAndShuffleConfig(telescopeConfigA, telescopeConfigB, useElectronicOffsetting, shuffleOffset, timePerPosition, shuffleCycles)

  given Cogen[GmosNodAndShuffleConfig] =
    Cogen[(Option[TelescopeConfigSpec], Option[TelescopeConfigSpec], Option[Boolean], Option[PosInt], Option[TimeSpan], Option[PosInt])]
      .contramap: c =>
        (c.explicitTelescopeConfigA, c.explicitTelescopeConfigB, c.explicitUseElectronicOffsetting.map(_.value), c.explicitShuffleOffset, c.explicitTimePerPosition, c.explicitShuffleCycles)

object ArbGmosNodAndShuffleConfig extends ArbGmosNodAndShuffleConfig
