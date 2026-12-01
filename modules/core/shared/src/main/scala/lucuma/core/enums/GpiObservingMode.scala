// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma
package core
package enums

import cats.Eval
import lucuma.core.util.Enumerated

/**
 * Enumerated type for GPI ObservingMode.
 * @group Enumerations
 */
enum GpiObservingMode(
  val tag:                  String,
  val shortName:            String,
  val longName:             String,
  val filter:               Option[GpiFilter],
  val filterIterable:       Boolean,
  val apodizer:             Option[GpiApodizer],
  val fpm:                  Option[GpiFPM],
  val lyot:                 Option[GpiLyot],
  val brightLimitPrism:     Option[BigDecimal],
  val brightLimitWollaston: Option[BigDecimal],
  val correspondingHMode:   Eval[GpiObservingMode]
) derives Enumerated:

  case CORON_Y_BAND
      extends GpiObservingMode(
        "CORON_Y_BAND",
        "Coronograph Y-band",
        "Coronograph Y-band",
        Some(GpiFilter.Y),
        false,
        Some(GpiApodizer.APOD_Y),
        Some(GpiFPM.FPM_Y),
        Some(GpiLyot.LYOT_080m12_03),
        Some(BigDecimal(0.050)),
        Some(BigDecimal(0.300)),
        Eval.later(Enumerated[GpiObservingMode].unsafeFromTag("CORON_H_BAND"))
      )

  case CORON_J_BAND
      extends GpiObservingMode(
        "CORON_J_BAND",
        "Coronograph J-band",
        "Coronograph J-band",
        Some(GpiFilter.J),
        false,
        Some(GpiApodizer.APOD_J),
        Some(GpiFPM.FPM_J),
        Some(GpiLyot.LYOT_080m12_04),
        Some(BigDecimal(0.050)),
        Some(BigDecimal(0.300)),
        Eval.later(Enumerated[GpiObservingMode].unsafeFromTag("CORON_H_BAND"))
      )

  case CORON_H_BAND
      extends GpiObservingMode(
        "CORON_H_BAND",
        "Coronograph H-band",
        "Coronograph H-band",
        Some(GpiFilter.H),
        false,
        Some(GpiApodizer.APOD_H),
        Some(GpiFPM.FPM_H),
        Some(GpiLyot.LYOT_080m12_04),
        Some(BigDecimal(0.050)),
        Some(BigDecimal(0.300)),
        Eval.later(Enumerated[GpiObservingMode].unsafeFromTag("CORON_H_BAND"))
      )

  case CORON_K1_BAND
      extends GpiObservingMode(
        "CORON_K1_BAND",
        "Coronograph K1-band",
        "Coronograph K1-band",
        Some(GpiFilter.K1),
        false,
        Some(GpiApodizer.APOD_K1),
        Some(GpiFPM.FPM_K1),
        Some(GpiLyot.LYOT_080m12_06_03),
        Some(BigDecimal(0.050)),
        Some(BigDecimal(0.300)),
        Eval.later(Enumerated[GpiObservingMode].unsafeFromTag("CORON_H_BAND"))
      )

  case CORON_K2_BAND
      extends GpiObservingMode(
        "CORON_K2_BAND",
        "Coronograph K2-band",
        "Coronograph K2-band",
        Some(GpiFilter.K2),
        false,
        Some(GpiApodizer.APOD_K2),
        Some(GpiFPM.FPM_K1),
        Some(GpiLyot.LYOT_080m12_07),
        Some(BigDecimal(0.050)),
        Some(BigDecimal(0.300)),
        Eval.later(Enumerated[GpiObservingMode].unsafeFromTag("CORON_H_BAND"))
      )

  case H_STAR
      extends GpiObservingMode(
        "H_STAR",
        "H_STAR",
        "H_STAR",
        Some(GpiFilter.H),
        false,
        Some(GpiApodizer.APOD_STAR),
        Some(GpiFPM.FPM_H),
        Some(GpiLyot.LYOT_080m12_03),
        Option.empty[BigDecimal],
        Option.empty[BigDecimal],
        Eval.later(Enumerated[GpiObservingMode].unsafeFromTag("H_STAR"))
      )
      with Enumerated.Obsolete

  case H_LIWA
      extends GpiObservingMode(
        "H_LIWA",
        "H_LIWA",
        "H_LIWA",
        Some(GpiFilter.H),
        false,
        Some(GpiApodizer.APOD_HL),
        Some(GpiFPM.FPM_K1),
        Some(GpiLyot.LYOT_080m12_04),
        Option.empty[BigDecimal],
        Option.empty[BigDecimal],
        Eval.later(Enumerated[GpiObservingMode].unsafeFromTag("H_LIWA"))
      )

  case DIRECT_Y_BAND
      extends GpiObservingMode(
        "DIRECT_Y_BAND",
        "Y direct",
        "Y direct",
        Some(GpiFilter.Y),
        true,
        Some(GpiApodizer.CLEAR),
        Some(GpiFPM.SCIENCE),
        Some(GpiLyot.OPEN),
        Some(BigDecimal(0.550)),
        Some(BigDecimal(0.750)),
        Eval.later(Enumerated[GpiObservingMode].unsafeFromTag("DIRECT_H_BAND"))
      )

  case DIRECT_J_BAND
      extends GpiObservingMode(
        "DIRECT_J_BAND",
        "J direct",
        "J direct",
        Some(GpiFilter.J),
        true,
        Some(GpiApodizer.CLEAR),
        Some(GpiFPM.SCIENCE),
        Some(GpiLyot.OPEN),
        Some(BigDecimal(0.550)),
        Some(BigDecimal(0.750)),
        Eval.later(Enumerated[GpiObservingMode].unsafeFromTag("DIRECT_H_BAND"))
      )

  case DIRECT_H_BAND
      extends GpiObservingMode(
        "DIRECT_H_BAND",
        "H direct",
        "H direct",
        Some(GpiFilter.H),
        true,
        Some(GpiApodizer.CLEAR),
        Some(GpiFPM.SCIENCE),
        Some(GpiLyot.OPEN),
        Some(BigDecimal(0.550)),
        Some(BigDecimal(0.750)),
        Eval.later(Enumerated[GpiObservingMode].unsafeFromTag("DIRECT_H_BAND"))
      )

  case DIRECT_K1_BAND
      extends GpiObservingMode(
        "DIRECT_K1_BAND",
        "K1 direct",
        "K1 direct",
        Some(GpiFilter.K1),
        true,
        Some(GpiApodizer.CLEAR),
        Some(GpiFPM.SCIENCE),
        Some(GpiLyot.OPEN),
        Some(BigDecimal(0.550)),
        Some(BigDecimal(0.750)),
        Eval.later(Enumerated[GpiObservingMode].unsafeFromTag("DIRECT_H_BAND"))
      )

  case DIRECT_K2_BAND
      extends GpiObservingMode(
        "DIRECT_K2_BAND",
        "K2 direct",
        "K2 direct",
        Some(GpiFilter.K2),
        true,
        Some(GpiApodizer.CLEAR),
        Some(GpiFPM.SCIENCE),
        Some(GpiLyot.OPEN),
        Some(BigDecimal(0.550)),
        Some(BigDecimal(0.750)),
        Eval.later(Enumerated[GpiObservingMode].unsafeFromTag("DIRECT_H_BAND"))
      )

  case NRM_Y
      extends GpiObservingMode(
        "NRM_Y",
        "Non Redundant Mask Y",
        "Non Redundant Mask Y",
        Some(GpiFilter.Y),
        true,
        Some(GpiApodizer.NRM),
        Some(GpiFPM.SCIENCE),
        Some(GpiLyot.OPEN),
        Option.empty[BigDecimal],
        Option.empty[BigDecimal],
        Eval.later(Enumerated[GpiObservingMode].unsafeFromTag("NRM_H"))
      )

  case NRM_J
      extends GpiObservingMode(
        "NRM_J",
        "Non Redundant Mask J",
        "Non Redundant Mask J",
        Some(GpiFilter.J),
        true,
        Some(GpiApodizer.NRM),
        Some(GpiFPM.SCIENCE),
        Some(GpiLyot.OPEN),
        Option.empty[BigDecimal],
        Option.empty[BigDecimal],
        Eval.later(Enumerated[GpiObservingMode].unsafeFromTag("NRM_H"))
      )

  case NRM_H
      extends GpiObservingMode(
        "NRM_H",
        "Non Redundant Mask H",
        "Non Redundant Mask H",
        Some(GpiFilter.H),
        true,
        Some(GpiApodizer.NRM),
        Some(GpiFPM.SCIENCE),
        Some(GpiLyot.OPEN),
        Option.empty[BigDecimal],
        Option.empty[BigDecimal],
        Eval.later(Enumerated[GpiObservingMode].unsafeFromTag("NRM_H"))
      )

  case NRM_K1
      extends GpiObservingMode(
        "NRM_K1",
        "Non Redundant Mask K1",
        "Non Redundant Mask K1",
        Some(GpiFilter.K1),
        true,
        Some(GpiApodizer.NRM),
        Some(GpiFPM.SCIENCE),
        Some(GpiLyot.OPEN),
        Option.empty[BigDecimal],
        Option.empty[BigDecimal],
        Eval.later(Enumerated[GpiObservingMode].unsafeFromTag("NRM_H"))
      )

  case NRM_K2
      extends GpiObservingMode(
        "NRM_K2",
        "Non Redundant Mask K2",
        "Non Redundant Mask K2",
        Some(GpiFilter.K2),
        true,
        Some(GpiApodizer.NRM),
        Some(GpiFPM.SCIENCE),
        Some(GpiLyot.OPEN),
        Option.empty[BigDecimal],
        Option.empty[BigDecimal],
        Eval.later(Enumerated[GpiObservingMode].unsafeFromTag("NRM_H"))
      )

  case DARK
      extends GpiObservingMode(
        "DARK",
        "Dark",
        "Dark",
        Some(GpiFilter.H),
        false,
        Some(GpiApodizer.APOD_H),
        Some(GpiFPM.FPM_H),
        Some(GpiLyot.BLANK),
        Some(BigDecimal(0.050)),
        Some(BigDecimal(0.300)),
        Eval.later(Enumerated[GpiObservingMode].unsafeFromTag("DARK"))
      )

  case UNBLOCKED_Y
      extends GpiObservingMode(
        "UNBLOCKED_Y",
        "Y Unblocked",
        "Y Unblocked",
        Some(GpiFilter.Y),
        false,
        Some(GpiApodizer.APOD_Y),
        Some(GpiFPM.SCIENCE),
        Some(GpiLyot.LYOT_080m12_03),
        Some(BigDecimal(0.400)),
        Some(BigDecimal(0.650)),
        Eval.later(Enumerated[GpiObservingMode].unsafeFromTag("UNBLOCKED_Y"))
      )

  case UNBLOCKED_J
      extends GpiObservingMode(
        "UNBLOCKED_J",
        "J Unblocked",
        "J Unblocked",
        Some(GpiFilter.J),
        false,
        Some(GpiApodizer.APOD_J),
        Some(GpiFPM.SCIENCE),
        Some(GpiLyot.LYOT_080m12_04),
        Some(BigDecimal(0.400)),
        Some(BigDecimal(0.650)),
        Eval.later(Enumerated[GpiObservingMode].unsafeFromTag("UNBLOCKED_J"))
      )

  case UNBLOCKED_H
      extends GpiObservingMode(
        "UNBLOCKED_H",
        "H Unblocked",
        "H Unblocked",
        Some(GpiFilter.H),
        false,
        Some(GpiApodizer.APOD_H),
        Some(GpiFPM.SCIENCE),
        Some(GpiLyot.LYOT_080m12_04),
        Some(BigDecimal(0.400)),
        Some(BigDecimal(0.650)),
        Eval.later(Enumerated[GpiObservingMode].unsafeFromTag("UNBLOCKED_H"))
      )

  case UNBLOCKED_K1
      extends GpiObservingMode(
        "UNBLOCKED_K1",
        "K1 Unblocked",
        "K1 Unblocked",
        Some(GpiFilter.K1),
        false,
        Some(GpiApodizer.APOD_K1),
        Some(GpiFPM.SCIENCE),
        Some(GpiLyot.LYOT_080m12_06_03),
        Some(BigDecimal(0.400)),
        Some(BigDecimal(0.650)),
        Eval.later(Enumerated[GpiObservingMode].unsafeFromTag("UNBLOCKED_K1"))
      )

  case UNBLOCKED_K2
      extends GpiObservingMode(
        "UNBLOCKED_K2",
        "K2 Unblocked",
        "K2 Unblocked",
        Some(GpiFilter.K2),
        false,
        Some(GpiApodizer.APOD_K2),
        Some(GpiFPM.SCIENCE),
        Some(GpiLyot.LYOT_080m12_07),
        Some(BigDecimal(0.400)),
        Some(BigDecimal(0.650)),
        Eval.later(Enumerated[GpiObservingMode].unsafeFromTag("UNBLOCKED_K2"))
      )

  case NONSTANDARD
      extends GpiObservingMode(
        "NONSTANDARD",
        "Nonstandard",
        "Nonstandard",
        Option.empty[GpiFilter],
        false,
        Option.empty[GpiApodizer],
        Option.empty[GpiFPM],
        Option.empty[GpiLyot],
        Option.empty[BigDecimal],
        Option.empty[BigDecimal],
        Eval.later(Enumerated[GpiObservingMode].unsafeFromTag("NONSTANDARD"))
      )
