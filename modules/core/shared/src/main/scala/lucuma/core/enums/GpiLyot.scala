// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma
package core
package enums
import lucuma.core.util.Enumerated

/**
 * Enumerated type for GPI Lyot.
 * @group Enumerations (Generated)
 */
enum GpiLyot(
  val tag: String,
  val shortName: String,
  val longName: String
) derives Enumerated:

  case BLANK extends GpiLyot("BLANK", "Blank", "Blank")
  case LYOT_080m12_03 extends GpiLyot("LYOT_080m12_03", "080m12_03", "080m12_03")
  case LYOT_080m12_04 extends GpiLyot("LYOT_080m12_04", "080m12_04", "080m12_04")
  case LYOT_080_04 extends GpiLyot("LYOT_080_04", "080_04", "080_04")
  case LYOT_080m12_06 extends GpiLyot("LYOT_080m12_06", "080m12_06", "080m12_06")
  case LYOT_080m12_04_c extends GpiLyot("LYOT_080m12_04_c", "080m12_04_c", "080m12_04_c")
  case LYOT_080m12_06_03 extends GpiLyot("LYOT_080m12_06_03", "080m12_06_03", "080m12_06_03")
  case LYOT_080m12_07 extends GpiLyot("LYOT_080m12_07", "080m12_07", "080m12_07")
  case LYOT_080m12_10 extends GpiLyot("LYOT_080m12_10", "080m12_10", "080m12_10")
  case OPEN extends GpiLyot("OPEN", "Open", "Open")
