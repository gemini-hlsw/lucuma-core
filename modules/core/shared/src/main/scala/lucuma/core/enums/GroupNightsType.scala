// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.enums

import lucuma.core.util.Enumerated

/**
 * How an AND group limits the nights on which its observations complete: not
 * at all, all on the same night, or within a number on each night.
 */
enum GroupNightsType(val tag: String) derives Enumerated:
  case AnyNight  extends GroupNightsType("any_night")
  case SameNight extends GroupNightsType("same_night")
  case PerNight  extends GroupNightsType("per_night")
