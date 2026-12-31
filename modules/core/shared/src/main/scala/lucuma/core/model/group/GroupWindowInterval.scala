// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.group

import cats.Eq
import cats.syntax.order.*
import lucuma.core.util.Timestamp

/**
 * One of a `GroupWindow`'s intervals: when the next element of a group may
 * start.  `startAfter` is never later than `startBy`.  An element starts with
 * its science (see `GroupTiming`).
 *
 * The interval doesn't consider how long the element takes, so starting by
 * `startBy` doesn't mean that the element will finish before dawn.
 *
 * @param startAfter the earliest time the element may start
 * @param startBy    the latest time the element may start, if anything limits it
 */
final case class GroupWindowInterval private (
  startAfter: Timestamp,
  startBy:    Option[Timestamp]
)

object GroupWindowInterval:

  /** The interval with these bounds, unless they are out of order. */
  def from(startAfter: Timestamp, startBy: Option[Timestamp]): Option[GroupWindowInterval] =
    Option.when(startBy.forall(startAfter <= _))(GroupWindowInterval(startAfter, startBy))

  /** The interval with these bounds, which must be in order. */
  def unsafeFrom(startAfter: Timestamp, startBy: Option[Timestamp]): GroupWindowInterval =
    from(startAfter, startBy).getOrElse:
      sys.error(s"Group window interval out of order: start after $startAfter, start by $startBy")

  given Eq[GroupWindowInterval] = Eq.fromUniversalEquals
