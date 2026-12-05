// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma
package core
package enums

import lucuma.core.util.Enumerated

enum FixedGridShape(val tag: String, val size: Int) derives Enumerated:
  case TwoByTwo     extends FixedGridShape("two_by_two", 2)
  case ThreeByThree extends FixedGridShape("three_by_three", 3)
