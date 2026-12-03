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
import lucuma.core.util.arb.ArbEnumerated
import org.scalacheck.*
import org.scalacheck.Arbitrary
import org.scalacheck.Arbitrary.arbitrary

trait ArbGmosNodAndShuffle {
  import ArbTelescopeConfig.given
  import ArbEnumerated.given
  import ArbRefined.given

  given Arbitrary[GmosNodAndShuffle] = Arbitrary(
    for {
      posA          <- arbitrary[TelescopeConfig]
      posB          <- arbitrary[TelescopeConfig]
      eOffset       <- arbitrary[GmosEOffsetting]
      shuffleOffset <- arbitrary[PosInt]
      shuffleCycles <- arbitrary[PosInt]
    } yield GmosNodAndShuffle(posA, posB, eOffset, shuffleOffset, shuffleCycles)
  )

  given Cogen[GmosNodAndShuffle] =
    Cogen[(TelescopeConfig, TelescopeConfig, GmosEOffsetting, PosInt, PosInt)].contramap(g =>
      (g.posA, g.posB, g.eOffset, g.shuffleOffset, g.shuffleCycles)
    )
}

object ArbGmosNodAndShuffle extends ArbGmosNodAndShuffle
