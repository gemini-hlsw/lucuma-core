// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma
package core
package enums

import cats.syntax.eq.*
import lucuma.core.math.Angle
import lucuma.core.util.Display
import lucuma.core.util.Enumerated

/**
 * The GMOS South focal plane units the IFU observing mode offers.
 *
 * See [[GmosNorthIfuFpu]]. The South also carries nod & shuffle units, which North does not.
 * They mask the target field down by 2" and the sky field altogether, to make room on the
 * detector for the shuffled charge, so they have no sky field: the sky comes from nodding
 * (OCS `GmosScienceAreaGeometry.ifuFOV`).
 */
enum GmosSouthIfuFpu(
  val tag: String,
  val shortName: String,
  val longName: String,
  val fpu: GmosSouthFpu,
  val fieldWidth: Angle,
  val isNodAndShuffle: Boolean
) derives Enumerated, Display:

  case TwoSlits      extends GmosSouthIfuFpu("TwoSlits",      "IFU-2",    "IFU 2 Slits",                  GmosSouthFpu.Ifu2Slits,   Angle.milliarcseconds.reverseGet(7000), false)
  case OneSlitRed    extends GmosSouthIfuFpu("OneSlitRed",    "IFU-R",    "IFU Right Slit (red)",         GmosSouthFpu.IfuRed,      Angle.milliarcseconds.reverseGet(3500), false)
  case OneSlitBlue   extends GmosSouthIfuFpu("OneSlitBlue",   "IFU-B",    "IFU Left Slit (blue)",         GmosSouthFpu.IfuBlue,     Angle.milliarcseconds.reverseGet(3500), false)
  case NsTwoSlits    extends GmosSouthIfuFpu("NsTwoSlits",    "IFU-NS-2", "IFU N and S 2 Slits",          GmosSouthFpu.IfuNS2Slits, Angle.milliarcseconds.reverseGet(5000), true)
  case NsOneSlitRed  extends GmosSouthIfuFpu("NsOneSlitRed",  "IFU-NS-R", "IFU N and S Right Slit (red)", GmosSouthFpu.IfuNSRed,    Angle.milliarcseconds.reverseGet(2500), true)
  case NsOneSlitBlue extends GmosSouthIfuFpu("NsOneSlitBlue", "IFU-NS-B", "IFU N and S Left Slit (blue)", GmosSouthFpu.IfuNSBlue,   Angle.milliarcseconds.reverseGet(2500), true)

  /** Nod & shuffle units have no sky field. */
  def hasSkyField: Boolean =
    !isNodAndShuffle

object GmosSouthIfuFpu:

  /**
   * The IFU aperture that widens to the given focal plane unit, if any.  The inverse of `fpu`.
   * Empty for every non-IFU unit.
   */
  def fromFpu(fpu: GmosSouthFpu): Option[GmosSouthIfuFpu] =
    Enumerated[GmosSouthIfuFpu].all.find(_.fpu === fpu)

