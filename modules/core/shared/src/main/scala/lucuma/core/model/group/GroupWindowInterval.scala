// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.group

import cats.Eq
import cats.syntax.order.*
import lucuma.core.util.Timestamp

/**
 * One of a `GroupWindow`'s intervals: when the next element of a group may be
 * observed.  The bounds are in order: `start` is never after `latestStart` or
 * `end`, nor `latestStart` after `end`.
 *
 * Fitting the observation into it (say, by its time estimate) is left to the
 * scheduler.
 *
 * @param start       the earliest time the element may start
 * @param latestStart the latest time the element may start, if anything limits
 *                    that short of `end`
 * @param end         the latest time the element may finish, if anything
 *                    limits it
 */
final case class GroupWindowInterval private (
  start:       Timestamp,
  latestStart: Option[Timestamp],
  end:         Option[Timestamp]
)

object GroupWindowInterval:

  /** The interval with these bounds, unless they are out of order. */
  def from(
    start:       Timestamp,
    latestStart: Option[Timestamp],
    end:         Option[Timestamp]
  ): Option[GroupWindowInterval] =
    val inOrder =
      latestStart.forall(start <= _) &&
      end.forall(e => start <= e && latestStart.forall(_ <= e))
    Option.when(inOrder)(GroupWindowInterval(start, latestStart, end))

  /** The interval with these bounds, which must be in order. */
  def unsafeFrom(
    start:       Timestamp,
    latestStart: Option[Timestamp],
    end:         Option[Timestamp]
  ): GroupWindowInterval =
    from(start, latestStart, end).getOrElse:
      sys.error(s"Group window interval out of order: start $start, latest start $latestStart, end $end")

  given Eq[GroupWindowInterval] = Eq.fromUniversalEquals
