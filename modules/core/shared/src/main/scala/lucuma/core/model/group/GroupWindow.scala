// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.group

import cats.Eq
import lucuma.core.util.TimestampInterval

/**
 * When the next element of an ongoing group may be observed, given the
 * completions so far.
 *
 * Each interval starts at the earliest time the element may *start*, and ends
 * at the latest time it may *finish*, or at `Timestamp.Max` when nothing
 * limits it.  Fitting the observation into one (say, by its time estimate) is
 * left to the scheduler.
 *
 * `allowed` is when the element may be observed without making the group
 * unschedulable.  It starts at the last completion, or later: after a strict
 * minimum interval, or at the end of the night in progress once it holds the
 * group's maximum observations per night.  It ends at the earliest of: after a
 * strict maximum interval, the end of the night for a same-night group, and
 * the end of the night in progress while it is short of the group's minimum
 * observations per night.  A strict interval stops limiting it once a waiver
 * accepts its violation.
 *
 * `preferred` is `allowed`, trimmed to start no earlier than the minimum
 * interval after the last completion, and to end no later than the maximum
 * interval after it, strict or not.  It is the same as `allowed` while the
 * intervals limit it.  The element is late once `preferred` has ended, by the
 * time since.  It is `None` when trimming leaves nothing, as when the night
 * ends before the minimum interval has passed, or the next night starts after
 * the maximum.
 *
 * The window reflects only the group's own constraints.  The program's active
 * period and each observation's timing windows also apply, and are left to the
 * scheduler to combine with it.
 */
final case class GroupWindow(
  preferred: Option[TimestampInterval],
  allowed:   TimestampInterval
)

object GroupWindow:

  given Eq[GroupWindow] = Eq.fromUniversalEquals
