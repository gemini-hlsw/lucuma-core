// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.enums

import lucuma.core.util.Enumerated

/**
 * How an AND group times its observations relative to one another: not at all,
 * at a cadence measured from start to start, or consecutively, with nothing in
 * between.
 */
enum GroupTimingType(val tag: String) derives Enumerated:
  case NoTiming    extends GroupTimingType("no_timing")
  case Cadence     extends GroupTimingType("cadence")
  case Consecutive extends GroupTimingType("consecutive")
