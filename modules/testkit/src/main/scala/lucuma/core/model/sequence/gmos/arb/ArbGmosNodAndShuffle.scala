// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.sequence.gmos
package arb

import eu.timepit.refined.scalacheck.numeric.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.*
import lucuma.core.math.arb.ArbRefined
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.arb.ArbTelescopeConfig
import lucuma.core.util.arb.ArbNewType
import org.scalacheck.*
import org.scalacheck.Arbitrary
import org.scalacheck.Arbitrary.arbitrary

trait ArbGmosNodAndShuffle {
  import ArbTelescopeConfig.given
  import ArbNewType.given
  import ArbRefined.given

  given Arbitrary[GmosNodAndShuffle] = Arbitrary(
    for {
      telescopeConfigA        <- arbitrary[TelescopeConfig]
      telescopeConfigB        <- arbitrary[TelescopeConfig]
      useElectronicOffsetting <- arbitrary[UseElectronicOffsetting]
      shuffleOffset           <- arbitrary[PosInt]
      shuffleCycles           <- arbitrary[PosInt]
    } yield GmosNodAndShuffle(telescopeConfigA, telescopeConfigB, useElectronicOffsetting, shuffleOffset, shuffleCycles)
  )

  given Cogen[GmosNodAndShuffle] =
    Cogen[(TelescopeConfig, TelescopeConfig, UseElectronicOffsetting, PosInt, PosInt)].contramap(g =>
      (g.telescopeConfigA, g.telescopeConfigB, g.useElectronicOffsetting, g.shuffleOffset, g.shuffleCycles)
    )
}

object ArbGmosNodAndShuffle extends ArbGmosNodAndShuffle
