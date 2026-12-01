// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma
package core
package enums
import lucuma.core.util.Enumerated

/**
 * Enumerated type for GPI Filter.
 * @group Enumerations
 */
enum GpiFilter(
  val tag:       String,
  val shortName: String,
  val longName:  String,
  val band:      Band
) derives Enumerated:

  case Y extends GpiFilter("Y", "Y", "Y", Band.Y)

  case J extends GpiFilter("J", "J", "J", Band.J)

  case H extends GpiFilter("H", "H", "H", Band.H)

  case K1 extends GpiFilter("K1", "K1", "K1", Band.K)

  case K2 extends GpiFilter("K2", "K2", "K2", Band.K)
