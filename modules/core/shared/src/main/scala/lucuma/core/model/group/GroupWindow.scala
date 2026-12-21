// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.group

import cats.Eq

/**
 * When the next element of an ongoing group may be observed, given what has
 * been observed so far.  While an element is executing, it is when that one
 * must finish, and nothing limits its start.
 *
 * `allowed` is when the element may be observed without making the group
 * unschedulable.  It starts at the last completion, or later: after a strict
 * cadence's minimum interval, or at the end of the night in progress once it
 * holds the group's maximum observations per night.  Its latest start is a
 * strict cadence's maximum interval after the last start, or, for a strict
 * consecutive group, the longest gap allowed after the last completion.  It
 * ends at the end of the night for a same-night or consecutive group, or while
 * the night in progress is short of the group's minimum observations per
 * night.  A limit stops applying once a waiver accepts its violation.
 *
 * `preferred` is `allowed`, trimmed by the group's timing as if it were strict.
 * It is the same as `allowed` while strict timing limits it.  The element is
 * late once the latest start of `preferred` has passed, by the time since.  It
 * is `None` when trimming leaves nothing, as when the night ends before the
 * minimum interval has passed, or the next night starts after the maximum.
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
