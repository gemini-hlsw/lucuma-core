// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.math.validation

import eu.timepit.refined.api.Refined
import eu.timepit.refined.api.RefinedTypeOps
import eu.timepit.refined.numeric.Interval
import lucuma.core.math.Angle
import lucuma.core.math.Declination
import lucuma.core.math.Epoch
import lucuma.core.math.HourAngle
import lucuma.core.math.RightAscension
import lucuma.core.math.validation.MathValidators.Decimals
import lucuma.core.refined.auto.*
import lucuma.core.syntax.string.*
import lucuma.core.syntax.validation.*
import lucuma.core.validation.*
import spire.math.Rational

trait MathValidators {

  val epoch: InputValidSplitEpi[Epoch] =
    InputValidSplitEpi.fromPrism(Epoch.fromString, "Invalid epoch".refined)

  val epochNoScheme:InputValidWedge[Epoch] =
    InputValidWedge.fromFormat(Epoch.fromStringNoScheme, "Invalid epoch".refined)

  val angleArcSec: InputValidSplitEpi[Angle] =
    InputValidSplitEpi(
      _.parseBigDecimalOption
        .map(Angle.fromBigDecimalArcseconds)
        .toRight("Invalid Angle")
        .toEitherErrorsUnsafe,
      a => (a.toMicroarcseconds / 1000000.0).toString
    )

  private def roundAngleSignedArcSec(angle: Angle): Angle =
    Angle.signedDecimalArcseconds.reverseGet(
      (Angle.signedDecimalArcseconds.get(angle) * 100)
        .setScale(0, scala.math.BigDecimal.RoundingMode.HALF_UP) / 100 + 0.0
    )

  val roundedAngleSignedArcSec: InputValidWedge[Angle] =
    InputValidWedge(
      _.parseBigDecimalOption.map(Angle.signedDecimalArcseconds.reverseGet).map(roundAngleSignedArcSec)
      .toRight("Invalid Angle")
      .toEitherErrorsUnsafe,
      a => f"${Angle.signedDecimalArcseconds.get(roundAngleSignedArcSec(a))}%.2f".replace("-0.00", "0.00")
    )

  private def roundDegrees(angle: Angle): Angle =
    Angle.fromBigDecimalDegrees(
      (angle.toBigDecimalDegrees * 100)
        .setScale(0, scala.math.BigDecimal.RoundingMode.HALF_UP) / 100 + 0.0
    )

  val roundedAngleDegrees: InputValidWedge[Angle] =
    InputValidWedge(
      _.parseBigDecimalOption
        .map(Angle.fromBigDecimalDegrees)
        .map(roundDegrees)
        .toRight("Invalid Angle")
        .toEitherErrorsUnsafe,
      a => f"${roundDegrees(a).toBigDecimalDegrees}%.2f".replace("360.00", "0.00")
    )

  val roundedAngleSignedDegrees: InputValidWedge[Angle] =
    InputValidWedge(
      roundedAngleDegrees.getValid,
      a =>
        f"${roundDegrees(a).toSignedBigDecimalDegrees}%.2f"
          .replace("-0.00", "0.00")
          .replaceAll("^180.00", "-180.00")
    )

  val rightAscension: InputValidSplitEpi[RightAscension] =
    InputValidSplitEpi(
      s =>
        RightAscension.fromStringHMS
          .getOption(s)
          .toRight("Invalid Right Ascension")
          .toEitherErrorsUnsafe,
      RightAscension.fromStringHMS.reverseGet
    )

  /** Rounds a value in micro-units, half away from zero, to `decimals` decimal places. */
  private def roundMicros(micros: Long, decimals: Decimals): Long = {
    val step = scala.math.pow(10, 6 - decimals.value).toLong
    Rational(micros, step).round.toLong * step
  }

  /** Removes the decimal places after `decimals` from a sexagesimal text with 6 decimal places. */
  private def dropDecimals(sexagesimal: String, decimals: Decimals): String =
    sexagesimal.dropRight(if (decimals.value == 0) 7 else 6 - decimals.value)

  /**
   * Rounds to `decimals` decimal places of a second, with a carry through all fields. 24h
   * becomes 0h.
   */
  def roundRA(ra: RightAscension, decimals: Decimals): RightAscension =
    RightAscension(HourAngle.fromMicroseconds(roundMicros(ra.toHourAngle.toMicroseconds, decimals)))

  /** Formats as HH:MM:SS with `decimals` decimal places, rounded as `roundRA` does. */
  def formatRA(ra: RightAscension, decimals: Decimals): String =
    dropDecimals(RightAscension.fromStringHMS.reverseGet(roundRA(ra, decimals)), decimals)

  val roundedRA: InputValidWedge[RightAscension] =
    InputValidWedge(
      rightAscension.getValid.andThen(_.map(roundRA(_, 3.refined))),
      formatRA(_, 3.refined)
    )

  val declination: InputValidSplitEpi[Declination] =
    InputValidSplitEpi(
      s =>
        Declination.fromStringSignedDMS
          .getOption(s)
          .toRight("Invalid Declination")
          .toEitherErrorsUnsafe,
      Declination.fromStringSignedDMS.reverseGet
    )

  /**
   * Rounds to `decimals` decimal places of an arcsecond, with a carry through all fields.
   * Rounds the signed value, so that south rounds away from zero as north does.
   */
  def roundDec(dec: Declination, decimals: Decimals): Declination = {
    val microArcSecs = roundMicros(Angle.signedMicroarcseconds.get(dec.toAngle), decimals)
    Declination.fromAngleWithCarry(Angle.fromMicroarcseconds(microArcSecs))._1
  }

  /**
   * Formats as +DD:MM:SS with `decimals` decimal places, rounded as `roundDec` does. A
   * value that rounds to zero has a + sign.
   */
  def formatDec(dec: Declination, decimals: Decimals): String =
    dropDecimals(Declination.fromStringSignedDMS.reverseGet(roundDec(dec, decimals)), decimals)

  val roundedDec: InputValidWedge[Declination] =
    InputValidWedge(
      declination.getValid.andThen(_.map(roundDec(_, 2.refined))),
      formatDec(_, 2.refined)
    )

  @deprecated("Renamed to roundedAngleSignedArcSec, it rounds rather than truncates", "0.278.0")
  val truncatedAngleSignedArcSec: InputValidWedge[Angle] = roundedAngleSignedArcSec

  @deprecated("Renamed to roundedAngleDegrees, it rounds rather than truncates", "0.278.0")
  val truncatedAngleDegrees: InputValidWedge[Angle] = roundedAngleDegrees

  @deprecated("Renamed to roundedAngleSignedDegrees, it rounds rather than truncates", "0.278.0")
  val truncatedAngleSignedDegrees: InputValidWedge[Angle] = roundedAngleSignedDegrees

  @deprecated("Renamed to roundedRA, it rounds rather than truncates", "0.278.0")
  val truncatedRA: InputValidWedge[RightAscension] = roundedRA

  @deprecated("Renamed to roundedDec, it rounds rather than truncates", "0.278.0")
  val truncatedDec: InputValidWedge[Declination] = roundedDec
}

object MathValidators extends MathValidators {

  /** A number of decimal places for sexagesimal rounding and formatting: 0 to 6. */
  type Decimals = Int Refined Interval.Closed[0, 6]
  object Decimals extends RefinedTypeOps.Numeric[Decimals, Int]
}
