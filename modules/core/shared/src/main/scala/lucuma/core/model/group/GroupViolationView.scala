// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.group

import cats.syntax.all.*
import lucuma.core.enums.ObservationQaState
import lucuma.core.model.Group
import lucuma.core.model.Observation
import lucuma.core.model.group.GroupConstraintViolation.Unwaivable
import lucuma.core.model.group.GroupConstraintViolation.Waivable
import lucuma.core.util.TimeSpan
import lucuma.core.util.time.format.formatDuration
import lucuma.core.util.time.format.formatNight

/**
 * How a violation of a group's constraints is described to users, in Explore
 * and in the emails that tell about it: its message, the element it names,
 * and what can be done about it.  The messages follow the catalog of the group
 * progress epic (sc-11825).
 *
 * The message is `before`, then the element it names, if any, then `after`,
 * so that the element can be shown by name, as a link or in bold.
 *
 * @param howToFix what to do about a violation that can't be waived
 * @param hint     advice shown with the message, for a violation that can be
 *                 waived
 * @param waivable the violation, when it can be waived
 */
final case class GroupViolationView(
  before:   String,
  element:  Option[Either[Group.Id, Observation.Id]],
  after:    String,
  howToFix: Option[String],
  hint:     Option[String],
  waivable: Option[GroupConstraintViolation.Waivable]
):

  /** The message, with the element named by `name`. */
  def message(name: Either[Group.Id, Observation.Id] => String): String =
    before + element.foldMap(name) + after

object GroupViolationView:

  private def interval(t: Option[TimeSpan], otherwise: String): String =
    t.fold(otherwise)(t => formatDuration(t.toDuration))

  /**
   * How to describe `violation` of a group with `constraints`.  `qaState`
   * gives the QA state of a rejected observation, when it is known.  A Pass
   * state isn't shown: a per-observation calibration is rejected with its
   * science observation whatever its own state, and an observation may have
   * passed since it was rejected.
   */
  def of(
    violation:   GroupConstraintViolation,
    constraints: GroupConstraints,
    qaState:     Observation.Id => Option[ObservationQaState]
  ): GroupViolationView =
    val timing   = constraints.fold(_.timing.some, _ => none)
    val cadence  = timing.flatMap(GroupTiming.cadence.getOption)
    val perNight =
      timing
        .flatMap(_.fold(_.nights.some, _.nights.some, _ => none))
        .flatMap(GroupNights.perNight.getOption)

    def waivable(
      w:      Waivable,
      before: String,
      e:      Option[Either[Group.Id, Observation.Id]],
      after:  String,
      hint:   Option[String] = none
    ): GroupViolationView =
      GroupViolationView(before, e, after, none, hint, w.some)

    def unwaivable(
      before:   String,
      e:        Option[Either[Group.Id, Observation.Id]],
      after:    String,
      howToFix: String
    ): GroupViolationView =
      GroupViolationView(before, e, after, howToFix.some, none, none)

    violation match
      case w @ Waivable.Order(e)                        =>
        waivable(w, "", e.some, " completed before an earlier element in this ordered group.")
      case w @ Waivable.MinimumInterval(e)              =>
        val min = interval(cadence.map(_.minimumInterval), "the minimum interval")
        waivable(w, s"The next observation started less than $min after ", e.some, " started.")
      case w @ Waivable.MaximumInterval(e)              =>
        val max = interval(cadence.flatMap(_.maximumInterval), "the maximum interval")
        waivable(w, s"The next observation didn't start within $max of the start of ", e.some, ".")
      case w @ Waivable.Consecutive(e)                  =>
        waivable(w, "The next observation didn't directly follow ", e.some, ".")
      case w @ Waivable.SameNight(n)                    =>
        waivable(
          w,
          s"Observations completed on ${formatNight(n)}, but the group wasn't finished that night.",
          none,
          ""
        )
      case w @ Waivable.ObservationsPerNightMinimum(n)  =>
        val min = perNight.fold("the minimum number of")(_.minimum.value.toString)
        waivable(w, s"Fewer than $min observations completed on ${formatNight(n)}.", none, "")
      case w @ Waivable.ObservationsPerNightMaximum(n)  =>
        val max = perNight
          .flatMap(_.maximum)
          .fold("the maximum number of")(_.value.toString)
        waivable(w, s"More than $max observations completed on ${formatNight(n)}.", none, "")
      case w @ Waivable.RejectedElement(e @ Right(oid)) =>
        val state = qaState(oid)
          .filterNot(_ === ObservationQaState.Pass)
          .fold("")(s => s" (${s.name})")
        waivable(
          w,
          "",
          e.some,
          s" was rejected in QA$state, so it can't count toward this group.",
          "Waive this if the group no longer needs it. To replace it, add a new observation to the group, then waive this one.".some
        )
      case w @ Waivable.RejectedElement(e @ Left(_))    =>
        waivable(
          w,
          "Every element of subgroup ",
          e.some,
          " was rejected in QA.",
          "Waive this if the group no longer needs it, or open the subgroup and waive its rejections there.".some
        )
      case Unwaivable.MultipleSites                     =>
        unwaivable(
          "This group's timing needs all observations at one site, but it uses both Gemini North and Gemini South.",
          none,
          "",
          "Move all observations to one site, or remove the group's cadence, consecutive timing or night limit."
        )
      case Unwaivable.InsufficientElements              =>
        val minimum = constraints.fold(_ => none, _.minimumRequired.value.some)
        unwaivable(
          minimum.fold("Too few observations remain to complete this group.")(n =>
            s"Too few observations remain to reach this group's minimum of $n."
          ),
          none,
          "",
          "Add or reactivate observations, or lower the minimum required."
        )
      case Unwaivable.SubgroupUnschedulable(g)          =>
        unwaivable(
          "Subgroup ",
          g.asLeft.some,
          " can no longer be completed. This group clears once its violations are waived or fixed.",
          "Open the subgroup and waive or fix its violations."
        )
