// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma
package core
package enums
import lucuma.core.util.Enumerated

/**
 * Enumerated type for GPI FPM.
 * @group Enumerations (Generated)
 */
enum GpiFPM(
  val tag: String,
  val shortName: String,
  val longName: String
) derives Enumerated:

  case OPEN extends GpiFPM("OPEN", "Open", "Open")
  case F50umPIN extends GpiFPM("F50umPIN", "50umPIN", "50umPIN")
  case WITH_DOT extends GpiFPM("WITH_DOT", "WITH_DOT", "WITH_DOT")
  case SCIENCE extends GpiFPM("SCIENCE", "SCIENCE", "SCIENCE")
  case FPM_K1 extends GpiFPM("FPM_K1", "FPM_K1", "FPM_K1")
  case FPM_H extends GpiFPM("FPM_H", "FPM_H", "FPM_H")
  case FPM_J extends GpiFPM("FPM_J", "FPM_J", "FPM_J")
  case FPM_Y extends GpiFPM("FPM_Y", "FPM_Y", "FPM_Y")
