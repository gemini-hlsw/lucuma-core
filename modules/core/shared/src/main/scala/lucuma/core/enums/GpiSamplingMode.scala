// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma
package core
package enums
import lucuma.core.util.Enumerated

/**
 * Enumerated type for GPI Sampling Mode.
 * @group Enumerations (Generated)
 */
enum GpiSamplingMode(
  val tag: String,
  val shortName: String,
  val longName: String
) derives Enumerated:

  case FAST extends GpiSamplingMode("FAST", "Fast", "Fast")
  case SINGLE_CDS extends GpiSamplingMode("SINGLE_CDS", "Single CDS", "Single CDS")
  case MULTIPLE_CDS extends GpiSamplingMode("MULTIPLE_CDS", "Multiple CDS", "Multiple CDS")
  case UTR extends GpiSamplingMode("UTR", "UTR", "UTR")
