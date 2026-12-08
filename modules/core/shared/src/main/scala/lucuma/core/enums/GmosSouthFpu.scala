// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma
package core
package enums

import cats.syntax.eq.*
import lucuma.core.math.Angle
import lucuma.core.util.Enumerated

/**
 * Enumerated type for GMOS South focal plane units.
 */
enum GmosSouthFpu(
  val tag: String,
  val shortName: String,
  val longName: String,
  val effectiveSlitWidth: Angle,
  val xOffset: Angle,
  val fpuType: GmosFpuType
) derives Enumerated:

  case NsLongSlit_0_50 extends GmosSouthFpu("NsLongSlit_0_50", "NS0.5\"",  "N&S 0.5 arcsec",           Angle.milliarcseconds.reverseGet( 500), Angle.fromDoubleArcseconds( 0.000), GmosFpuType.NodAndShuffle)
  case NsLongSlit_0_75 extends GmosSouthFpu("NsLongSlit_0_75", "NS0.75\"", "N&S 0.75 arcsec",          Angle.milliarcseconds.reverseGet( 750), Angle.fromDoubleArcseconds( 0.000), GmosFpuType.NodAndShuffle)
  case NsLongSlit_1_00 extends GmosSouthFpu("NsLongSlit_1_00", "NS1.0\"",  "N&S 1.0 arcsec",           Angle.milliarcseconds.reverseGet(1000), Angle.fromDoubleArcseconds( 0.000), GmosFpuType.NodAndShuffle)
  case NsLongSlit_1_50 extends GmosSouthFpu("NsLongSlit_1_50", "NS1.5\"",  "N&S 1.5 arcsec",           Angle.milliarcseconds.reverseGet(1500), Angle.fromDoubleArcseconds( 0.000), GmosFpuType.NodAndShuffle)
  case NsLongSlit_2_00 extends GmosSouthFpu("NsLongSlit_2_00", "NS2.0\"",  "N&S 2.0 arcsec",           Angle.milliarcseconds.reverseGet(2000), Angle.fromDoubleArcseconds( 0.000), GmosFpuType.NodAndShuffle)
  case LongSlit_0_25   extends GmosSouthFpu("LongSlit_0_25",   "0.25\"",   "Longslit 0.25 arcsec",     Angle.milliarcseconds.reverseGet( 250), Angle.fromDoubleArcseconds( 0.000), GmosFpuType.LongSlit)
  case LongSlit_0_50   extends GmosSouthFpu("LongSlit_0_50",   "0.50\"",   "Longslit 0.50 arcsec",     Angle.milliarcseconds.reverseGet( 500), Angle.fromDoubleArcseconds( 0.000), GmosFpuType.LongSlit)
  case LongSlit_0_75   extends GmosSouthFpu("LongSlit_0_75",   "0.75\"",   "Longslit 0.75 arcsec",     Angle.milliarcseconds.reverseGet( 750), Angle.fromDoubleArcseconds( 0.000), GmosFpuType.LongSlit)
  case LongSlit_1_00   extends GmosSouthFpu("LongSlit_1_00",   "1.0\"",    "Longslit 1.00 arcsec",     Angle.milliarcseconds.reverseGet(1000), Angle.fromDoubleArcseconds( 0.000), GmosFpuType.LongSlit)
  case LongSlit_1_50   extends GmosSouthFpu("LongSlit_1_50",   "1.5\"",    "Longslit 1.50 arcsec",     Angle.milliarcseconds.reverseGet(1500), Angle.fromDoubleArcseconds( 0.000), GmosFpuType.LongSlit)
  case LongSlit_2_00   extends GmosSouthFpu("LongSlit_2_00",   "2.0\"",    "Longslit 2.00 arcsec",     Angle.milliarcseconds.reverseGet(2000), Angle.fromDoubleArcseconds( 0.000), GmosFpuType.LongSlit)
  case LongSlit_5_00   extends GmosSouthFpu("LongSlit_5_00",   "5.0\"",    "Longslit 5.00 arcsec",     Angle.milliarcseconds.reverseGet(5000), Angle.fromDoubleArcseconds( 0.000), GmosFpuType.LongSlit)
  case Ifu2Slits       extends GmosSouthFpu("Ifu2Slits",       "IFU-2",    "IFU 2 Slits",              Angle.milliarcseconds.reverseGet( 310), Angle.fromDoubleArcseconds(31.750), GmosFpuType.Ifu)
  case IfuBlue         extends GmosSouthFpu("IfuBlue",         "IFU-B",    "IFU Left Slit (blue)",     Angle.milliarcseconds.reverseGet( 310), Angle.fromDoubleArcseconds(30.875), GmosFpuType.Ifu)
  case IfuRed          extends GmosSouthFpu("IfuRed",          "IFU-R",    "IFU Right Slit (red)",     Angle.milliarcseconds.reverseGet( 310), Angle.fromDoubleArcseconds(32.625), GmosFpuType.Ifu)
  case NsIfu2Slits     extends GmosSouthFpu("NsIfu2Slits",     "IFU-NS-2", "IFU N&S 2 Slits",          Angle.milliarcseconds.reverseGet( 310), Angle.fromDoubleArcseconds(31.750), GmosFpuType.Ifu)
  case NsIfuBlue       extends GmosSouthFpu("NsIfuBlue",       "IFU-NS-B", "IFU N&S Left Slit (blue)", Angle.milliarcseconds.reverseGet( 310), Angle.fromDoubleArcseconds(30.875), GmosFpuType.Ifu)
  case NsIfuRed        extends GmosSouthFpu("NsIfuRed",        "IFU-NS-R", "IFU N&S Right Slit (red)", Angle.milliarcseconds.reverseGet( 310), Angle.fromDoubleArcseconds(32.625), GmosFpuType.Ifu)
  case Pinhole         extends GmosSouthFpu("Pinhole",         "Pinhole",  "GMOS-S Pinhole Mask",      Angle.Angle0,                           Angle.Angle0,                       GmosFpuType.MOS)

  def isIFU: Boolean = fpuType === GmosFpuType.Ifu
