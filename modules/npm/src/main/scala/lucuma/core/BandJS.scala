// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core

import lucuma.core.enums.Band

import scala.scalajs.js

final class BandJS(band: Band) extends js.Object:
  val shortName: String = band.shortName
  val longName: String  = band.longName
  val start: Int        = band.start.toPicometers.value.value
  val center: Int       = band.center.toPicometers.value.value
  val end: Int          = band.end.toPicometers.value.value
