// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma
package core
package enums

import lucuma.core.util.Enumerated

enum RandomOffsetShape(val tag: String) derives Enumerated:
  case Square extends RandomOffsetShape("square")
  case Circle extends RandomOffsetShape("circle")
