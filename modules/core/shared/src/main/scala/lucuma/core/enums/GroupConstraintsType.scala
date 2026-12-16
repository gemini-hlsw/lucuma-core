// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.enums

import lucuma.core.util.Enumerated

/**
 * The type of a group's constraints: an AND group requires all of its
 * elements and may constrain their timing, an OR group requires some number
 * of them and nothing more.
 */
enum GroupConstraintsType(val tag: String) derives Enumerated:
  case And extends GroupConstraintsType("and")
  case Or  extends GroupConstraintsType("or")
