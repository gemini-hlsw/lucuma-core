// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma
package core
package enums
import lucuma.core.util.Enumerated

/**
 * Enumerated type for GPI Apodizer.
 * @group Enumerations (Generated)
 */
enum GpiApodizer(
  val tag: String,
  val shortName: String,
  val longName: String
) derives Enumerated:

  case CLEAR extends GpiApodizer("CLEAR", "Clear", "Clear")
  case CLEARGP extends GpiApodizer("CLEARGP", "CLEAR GP", "CLEAR GP")
  case APOD_Y extends GpiApodizer("APOD_Y", "APOD_Y_56", "APOD_Y_56")
  case APOD_J extends GpiApodizer("APOD_J", "APOD_J_56", "APOD_J_56")
  case APOD_H extends GpiApodizer("APOD_H", "APOD_H_56", "APOD_H_56")
  case APOD_K1 extends GpiApodizer("APOD_K1", "APOD_K1_56", "APOD_K1_56")
  case APOD_K2 extends GpiApodizer("APOD_K2", "APOD_K2_56", "APOD_K2_56")
  case NRM extends GpiApodizer("NRM", "NRM", "NRM")
  case APOD_HL extends GpiApodizer("APOD_HL", "APOD_HL", "APOD_HL")
  case APOD_STAR extends GpiApodizer("APOD_STAR", "APOD_star", "APOD_star") with Enumerated.Obsolete
  case ND3 extends GpiApodizer("ND3", "ND3", "ND3")
