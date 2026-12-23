// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.sequence.gmos
package arb

import lucuma.core.enums.GmosNorthIfuFpu
import lucuma.core.enums.GmosSouthIfuFpu
import lucuma.core.util.arb.ArbEnumerated
import org.scalacheck.Arbitrary
import org.scalacheck.Arbitrary.arbitrary
import org.scalacheck.Cogen
import org.scalacheck.Gen

trait ArbGmosIfuFpu:
  import ArbEnumerated.given

  given Arbitrary[GmosIfuFpu] = Arbitrary:
    Gen.oneOf(
      arbitrary[GmosNorthIfuFpu].map(GmosIfuFpu.North(_)),
      arbitrary[GmosSouthIfuFpu].map(GmosIfuFpu.South(_))
    )

  given Cogen[GmosIfuFpu] =
    Cogen[Either[GmosNorthIfuFpu, GmosSouthIfuFpu]].contramap(_.fold(Left(_), Right(_)))

object ArbGmosIfuFpu extends ArbGmosIfuFpu
