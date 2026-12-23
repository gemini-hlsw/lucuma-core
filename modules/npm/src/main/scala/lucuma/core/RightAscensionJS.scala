// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core

import lucuma.core.math.RightAscension
import lucuma.core.math.validation.MathValidators

import scala.scalajs.js

final class RightAscensionJS(ra: RightAscension) extends js.Object:

  private val ha = ra.toHourAngle

  val hms: String             = MathValidators.roundedRA.reverseGet(ra)
  val hours: Double           = ha.toDoubleHours
  val degrees: Double         = ra.toAngle.toDoubleDegrees
  val microseconds: js.BigInt = js.BigInt(ha.toMicroseconds.toString())
