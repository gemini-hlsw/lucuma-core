// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.sequence.flamingos2.arb

import lucuma.core.enums.MosPreImaging
import lucuma.core.enums.UseElectronicOffsetting
import lucuma.core.model.sequence.flamingos2.Flamingos2StaticConfig
import lucuma.core.util.arb.ArbEnumerated
import lucuma.core.util.arb.ArbNewType
import org.scalacheck.Arbitrary
import org.scalacheck.Arbitrary.*
import org.scalacheck.Cogen

trait ArbFlamingos2StaticConfig:

  import ArbEnumerated.given
  import ArbNewType.given

  given Arbitrary[Flamingos2StaticConfig] = Arbitrary(
    for
      mosPreImaging           <- arbitrary[MosPreImaging]
      useElectronicOffsetting <- arbitrary[UseElectronicOffsetting]
    yield Flamingos2StaticConfig(mosPreImaging, useElectronicOffsetting)
  )

  given Cogen[Flamingos2StaticConfig] =
    Cogen[(MosPreImaging, UseElectronicOffsetting)]
      .contramap(s => (s.mosPreImaging, s.useElectronicOffsetting))

object ArbFlamingos2StaticConfig extends ArbFlamingos2StaticConfig
