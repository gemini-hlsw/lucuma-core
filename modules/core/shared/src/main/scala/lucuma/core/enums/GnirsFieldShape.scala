// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.enums

import lucuma.core.util.Display
import lucuma.core.util.Enumerated

/**
 * The part of the GNIRS imaging field a filter illuminates.
 */
enum GnirsFieldShape(
  val tag:         String,
  val description: String
) derives Enumerated, Display:
  case Circular extends GnirsFieldShape("circular", "Circular")
  case Keyhole  extends GnirsFieldShape("keyhole",  "Keyhole")
