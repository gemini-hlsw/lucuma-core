// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.group

import cats.Eq
import lucuma.core.enums.GroupConstraintViolationCode
import lucuma.core.model.Group
import lucuma.core.model.Observation
import lucuma.core.model.ObservingNight

/**
 * One particular violation of a group's constraints: its kind
 * (`GroupConstraintViolationCode`) and where in the group it happened.  The
 * location tells a violation apart from others of the same kind, so that each
 * may be waived on its own (see `GroupConstraintWaiver`).
 *
 * Only `Waivable` violations may be waived.  `Unwaivable` ones are fixed
 * instead.
 *
 * A group element is identified by `Left` of its group id when it is a
 * subgroup, or `Right` of its observation id.
 */
sealed trait GroupConstraintViolation:

  /** The kind of violation. */
  def code: GroupConstraintViolationCode

object GroupConstraintViolation:

  /** A violation that a waiver may accept. */
  enum Waivable extends GroupConstraintViolation:

    /**
     * In an ordered group, `element` completed before an earlier element: one
     * still incomplete, or completed later.
     */
    case Order(element: Either[Group.Id, Observation.Id])

    /**
     * An element started before a cadence's minimum interval had passed since
     * the start of `after`, the element started before it.
     */
    case MinimumInterval(after: Either[Group.Id, Observation.Id])

    /**
     * The next element after `after` started later than a cadence's maximum
     * interval after it did, or the maximum interval since it started has
     * passed without another.
     */
    case MaximumInterval(after: Either[Group.Id, Observation.Id])

    /**
     * A consecutive group's sequence was broken in or after `after`: another
     * observation took the telescope before the group was done, or the next
     * observation started too long after `after` completed, or hasn't started
     * and too long has passed.  It is one violation however many of these
     * happened.
     */
    case Consecutive(after: Either[Group.Id, Observation.Id])

    /**
     * A same-night or consecutive group's completions on `night` didn't finish
     * it: completions followed on a later night, or the night ended (or would
     * end before the minimum interval passed) with elements still to observe.
     */
    case SameNight(night: ObservingNight)

    /**
     * `night`, on which at least one of the group's observations completed,
     * ended with fewer than the group's minimum observations per night.
     */
    case ObservationsPerNightMinimum(night: ObservingNight)

    /**
     * More than the group's maximum observations per night completed on
     * `night`.
     */
    case ObservationsPerNightMaximum(night: ObservingNight)

    /**
     * `element` of an AND group was rejected in QA: an observation whose QA
     * state is usable or fail, or a subgroup whose elements were all
     * rejected.  It can never count as complete, so the group needs it until
     * a waiver accepts its rejection, which takes it out of the group's
     * requirement.  (To replace it, add a new element and waive this one.)
     * A group whose elements are all rejected, and all waived, is left with
     * nothing to observe: it is empty.
     */
    case RejectedElement(element: Either[Group.Id, Observation.Id])

    override def code: GroupConstraintViolationCode =
      this match
        case Order(_)                       => GroupConstraintViolationCode.Order
        case MinimumInterval(_)             => GroupConstraintViolationCode.MinimumInterval
        case MaximumInterval(_)             => GroupConstraintViolationCode.MaximumInterval
        case Consecutive(_)                 => GroupConstraintViolationCode.Consecutive
        case SameNight(_)                   => GroupConstraintViolationCode.SameNight
        case ObservationsPerNightMinimum(_) => GroupConstraintViolationCode.ObservationsPerNightMinimum
        case ObservationsPerNightMaximum(_) => GroupConstraintViolationCode.ObservationsPerNightMaximum
        case RejectedElement(_)             => GroupConstraintViolationCode.RejectedElement

  /**
   * A violation fixed rather than waived: observations at more than one site
   * by moving them to one site, too few elements in an OR group by lowering
   * its minimum or adding a replacement, and an unschedulable subgroup by
   * fixing or waiving its own violations.
   */
  enum Unwaivable extends GroupConstraintViolation:

    /**
     * A group with a cadence, consecutive timing or a night limit has
     * observations at more than one site.
     */
    case MultipleSites

    /** Too few viable elements remain to reach an OR group's minimum. */
    case InsufficientElements

    /** `subgroup`, which the group needs, can no longer be completed. */
    case SubgroupUnschedulable(subgroup: Group.Id)

    override def code: GroupConstraintViolationCode =
      this match
        case MultipleSites            => GroupConstraintViolationCode.MultipleSites
        case InsufficientElements     => GroupConstraintViolationCode.InsufficientElements
        case SubgroupUnschedulable(_) => GroupConstraintViolationCode.SubgroupUnschedulable

  object Waivable:
    given Eq[Waivable] = Eq.fromUniversalEquals

  object Unwaivable:
    given Eq[Unwaivable] = Eq.fromUniversalEquals

  given Eq[GroupConstraintViolation] =
    Eq.fromUniversalEquals
