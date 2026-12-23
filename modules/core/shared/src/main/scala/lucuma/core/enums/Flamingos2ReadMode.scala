// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.enums

import cats.syntax.order.*
import lucuma.core.syntax.timespan.*
import lucuma.core.util.Enumerated
import lucuma.core.util.TimeSpan


/**
 * Enumerated type for Flamingos2 read modes.
 * @group Enumerations
 */
enum Flamingos2ReadMode(
  val tag: String,
  val shortName: String,
  val longName: String,
  val description: String,
  val minimumExposureTime: TimeSpan,
  val recommendedExposureTime: TimeSpan,
  val readoutTime: TimeSpan,
  val readCount: Flamingos2Reads,
  val readNoise: Double
) derives Enumerated:

  case Bright extends Flamingos2ReadMode("Bright", "bright", "Bright Object", "Strong Source",  2.secTimeSpan,  5.secTimeSpan,  8.secTimeSpan, Flamingos2Reads.Reads_1, 11.7)
  case Medium extends Flamingos2ReadMode("Medium", "medium", "Medium Object", "Medium Source",  8.secTimeSpan, 21.secTimeSpan, 14.secTimeSpan, Flamingos2Reads.Reads_4, 6.0)
  case Faint  extends Flamingos2ReadMode("Faint",  "faint",  "Faint Object",  "Weak Source",   14.secTimeSpan, 85.secTimeSpan, 20.secTimeSpan, Flamingos2Reads.Reads_8, 5.0)

object Flamingos2ReadMode:

  def forExposureTime(t: TimeSpan): Flamingos2ReadMode =
    if t >= Faint.recommendedExposureTime then Faint
    else if t >= Medium.recommendedExposureTime then Medium
    else Bright

  /**
   * The read mode of a time and count science exposure of `t` when none is
   * chosen. Spectroscopy follows `forExposureTime`. Imaging stays on
   * Bright, so the other read modes are always an explicit choice there.
   */
  def auto(scienceMode: ScienceMode, t: TimeSpan): Flamingos2ReadMode =
    scienceMode match
      case ScienceMode.Spectroscopy => forExposureTime(t)
      case ScienceMode.Imaging      => Bright