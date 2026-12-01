// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.enums

import lucuma.core.util.Display
import lucuma.core.util.Enumerated

/**
 * GMOS IFU acquisition ROI options.
 *
 * Unlike the long slit these widen rather than narrow: the image through the IFU is always Full
 * Frame, because both bundles have to be visible and the sky bundle sits 60" from the target.
 *
 * The IFU is also positioned off-axis, so the initial imaging step must read out either CCD2 or
 * the full frame.  The central stamp does not contain the IFU field, so `StampFullFrame` is
 * obsolete: it is kept only so that existing data can still be read, and must not be offered or
 * accepted as a new selection.
 *
 * @param tag database tag
 * @param name display name
 * @param imagingRoi ROI to use for the imaging step
 * @param ifuRoi ROI to use for the steps taken through the IFU
 * @param obsolete true if the option is no longer valid and should not be offered
 */
enum GmosIfuAcquisitionRoi(
  val tag:        String,
  val name:       String,
  val imagingRoi: GmosRoi,
  val ifuRoi:     GmosRoi,
  val obsolete:   Boolean
) derives Enumerated, Display:

  case Ccd2FullFrame extends GmosIfuAcquisitionRoi(
    "Ccd2FullFrame",
    "CCD2 + Full Frame",
    GmosRoi.Ccd2,
    GmosRoi.FullFrame,
    false
  )

  case StampFullFrame extends GmosIfuAcquisitionRoi(
    "StampFullFrame",
    "Stamp + Full Frame",
    GmosRoi.CentralStamp,
    GmosRoi.FullFrame,
    true
  )

  case FullFrame extends GmosIfuAcquisitionRoi(
    "FullFrame",
    "Full Frame",
    GmosRoi.FullFrame,
    GmosRoi.FullFrame,
    false
  )

object GmosIfuAcquisitionRoi:

  /** The default acquisition ROI, for science and calibrations alike. */
  val Default: GmosIfuAcquisitionRoi =
    Ccd2FullFrame

  /** The options that may be selected: all but the obsolete ones. */
  val Selectable: List[GmosIfuAcquisitionRoi] =
    values.toList.filterNot(_.obsolete)

  /**
   * Selects the default acquisition ROI for science or calibration role.
   * calibrationRole = None => science
   */
  @deprecated("The default no longer depends on the calibration role; use `Default`.")
  def defaultForScienceOrCalibration(calibrationRole: Option[CalibrationRole]): GmosIfuAcquisitionRoi =
    Default
