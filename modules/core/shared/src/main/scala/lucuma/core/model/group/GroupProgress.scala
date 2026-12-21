// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.group

import cats.Eq
import cats.data.NonEmptyList
import cats.data.NonEmptySet
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.GroupConstraintViolationCode
import lucuma.core.enums.GroupStatus

/**
 * A group's progress toward satisfying its constraints, with the information
 * relevant to each status.
 */
sealed trait GroupProgress:
  def status: GroupStatus

  /**
   * The number of the group's complete elements that count toward it (a
   * subgroup counts as one element), out of the `required` that every status
   * but empty carries.  An ordered group's elements after the first
   * `required` don't count, nor do an unordered group's completions after it
   * is complete.  Zero for an empty or pending group.
   */
  def completed: NonNegInt

  /**
   * The waivers that accept violations of the group's constraints that would
   * otherwise have made it unschedulable.  Only an ongoing, complete or
   * unschedulable group may have them, and an empty group whose rejected
   * elements are all waived.
   */
  def waived: List[GroupConstraintWaiver]

  /**
   * The violations of the group's constraints that its own settings let pass,
   * so that no waiver is needed for them: the interval violations of a cadence,
   * and the broken sequence of a consecutive group, that isn't strict.  They are
   * reported, but don't make the group unschedulable.  A violation that a
   * waiver accepts is listed by its waiver in `waived` instead.  Only an
   * ongoing, complete or unschedulable group may have them.
   */
  def permitted: List[GroupConstraintViolation.Waivable]

  /**
   * The violations that block the group: the `violations` of an
   * unschedulable group, and none for any other status.
   */
  def blockingViolations: List[GroupConstraintViolation] =
    this match
      case u: GroupProgress.Unschedulable => u.violations.toList
      case _                              => Nil

object GroupProgress:

  /**
   * The group has nothing to observe: no elements, or only inactive
   * observations, observations declared complete without ever having been
   * observed, empty subgroups, and elements rejected in QA whose rejections
   * are waived.  It requires nothing, and its parent group leaves it out.
   * `waived` lists the waivers of its rejected elements, when that is why
   * nothing is left.
   */
  final case class Empty(
    override val waived: List[GroupConstraintWaiver] = Nil
  ) extends GroupProgress:
    override def status: GroupStatus = GroupStatus.Empty
    override def completed: NonNegInt = NonNegInt.MinValue
    override def permitted: List[GroupConstraintViolation.Waivable] = Nil

  /** Nothing has started, so nothing is complete. */
  final case class Pending(
    required: PosInt
  ) extends GroupProgress:
    override def status: GroupStatus = GroupStatus.Pending
    override def completed: NonNegInt = NonNegInt.MinValue
    override def waived: List[GroupConstraintWaiver] = Nil
    override def permitted: List[GroupConstraintViolation.Waivable] = Nil

  /**
   * Execution has started, and fewer elements are complete than the group
   * requires (with enough, it would be complete or unschedulable).  The
   * exception is a group with a minimum number of observations per night:
   * having enough, it stays ongoing while the night in progress is short of
   * that minimum and may still take an extra observation.
   *
   * `nextWindow` is set when the group's constraints restrict when the next
   * element may start, given what has been observed so far, unless an
   * observation is executing.
   */
  final case class Ongoing(
    completed:  NonNegInt,
    required:   PosInt,
    nextWindow: Option[GroupWindow],
    override val waived: List[GroupConstraintWaiver] = Nil,
    override val permitted: List[GroupConstraintViolation.Waivable] = Nil
  ) extends GroupProgress:
    override def status: GroupStatus = GroupStatus.Ongoing

  /**
   * At least as many elements are complete as the group requires, and every
   * constraint is met, or its violations waived or permitted.
   */
  final case class Complete(
    completed: NonNegInt,
    required:  PosInt,
    override val waived: List[GroupConstraintWaiver] = Nil,
    override val permitted: List[GroupConstraintViolation.Waivable] = Nil
  ) extends GroupProgress:
    override def status: GroupStatus = GroupStatus.Complete

  /**
   * The group can no longer be completed, for the given reasons: its
   * `violations` of its constraints that are neither waived nor permitted.
   */
  final case class Unschedulable(
    completed:  NonNegInt,
    required:   PosInt,
    violations: NonEmptyList[GroupConstraintViolation],
    override val waived: List[GroupConstraintWaiver] = Nil,
    override val permitted: List[GroupConstraintViolation.Waivable] = Nil
  ) extends GroupProgress:
    override def status: GroupStatus = GroupStatus.Unschedulable

    /** The kinds of the violations. */
    def codes: NonEmptySet[GroupConstraintViolationCode] =
      violations.map(_.code).toNes

  given Eq[GroupProgress] = Eq.fromUniversalEquals
