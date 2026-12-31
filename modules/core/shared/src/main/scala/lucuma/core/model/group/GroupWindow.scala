// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.group

import cats.Eq

/**
 * When the next element of an ongoing group may start, given what has been
 * observed so far.  An element starts with its science, so the window stays the
 * same while one is being acquired.  There is no window while an observation's
 * science is executing.
 *
 * `allowed` is when the element may start without making the group
 * unschedulable.  It may start after the last completion, or later: after a
 * strict cadence's minimum interval, or at the next nautical dusk once the night
 * in progress holds the group's maximum observations per night.  It must start
 * by the earliest of these that apply:
 *
 *  - for a strict cadence, the maximum interval after the last start;
 *  - for a strict consecutive group, the longest gap allowed after the last
 *    completion;
 *  - for a same-night or consecutive group, or while the night in progress is
 *    short of the group's minimum observations per night, nautical dawn.
 *
 * A limit stops applying once a waiver accepts its violation.
 *
 * `preferred` is `allowed`, trimmed by the group's timing as if it were strict.
 * It is the same as `allowed` while strict timing limits it.  The element is
 * late once the `startBy` of `preferred` has passed, by the time since.  It is
 * `None` when nothing is left, as when dawn comes before the minimum interval
 * has passed, or the next dusk after the maximum.
 *
 * An observation that runs past dawn still belongs to its night, which isn't
 * over, and so can't make the group unschedulable, until 14:00 local time.  So
 * the element may have to start by a dawn that `startAfter` already follows.
 * Then `allowed` is empty (its `startBy` is its `startAfter`) and `preferred` is
 * `None`.
 *
 * The window reflects only the group's own constraints.  The program's active
 * period and each observation's timing windows also apply, and are left to the
 * scheduler to combine with it.
 */
final case class GroupWindow(
  preferred: Option[GroupWindowInterval],
  allowed:   GroupWindowInterval
)

object GroupWindow:

  given Eq[GroupWindow] = Eq.fromUniversalEquals
