// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.enums

import lucuma.core.util.NewBoolean

/**
 * Whether small offsets are made by moving the guide point of the on-instrument
 * wavefront sensor, rather than its probe.
 */
object UseElectronicOffsetting extends NewBoolean
type UseElectronicOffsetting = UseElectronicOffsetting.Type
