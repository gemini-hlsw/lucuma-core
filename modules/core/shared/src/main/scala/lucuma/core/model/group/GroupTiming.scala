// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.group

import cats.Eq
import cats.derived.*
import lucuma.core.enums.GroupTimingType
import lucuma.core.util.TimeSpan
import monocle.Focus
import monocle.Lens
import monocle.Prism
import monocle.macros.GenPrism

/**
 * How an AND group times its observations relative to one another.
 *
 * An observation starts with its science: the first event of the first step of
 * its science sequence, whatever kind of step that is.  Its slew and
 * acquisition come before its start.  (A visitor instrument records nothing but
 * slews, so there it starts with the first of them.)  It completes with its
 * last event, or, for a visitor instrument, where its time charge ends.
 *
 * A group with a cadence, consecutive timing or a night limit must have all of
 * its observations at one site.
 */
sealed trait GroupTiming derives Eq:
  def fold[A](
    noTiming:    GroupTiming.NoTiming    => A,
    cadence:     GroupTiming.Cadence     => A,
    consecutive: GroupTiming.Consecutive => A
  ): A =
    this match
      case n: GroupTiming.NoTiming    => noTiming(n)
      case c: GroupTiming.Cadence     => cadence(c)
      case c: GroupTiming.Consecutive => consecutive(c)

  def timingType: GroupTimingType =
    fold(_ => GroupTimingType.NoTiming, _ => GroupTimingType.Cadence, _ => GroupTimingType.Consecutive)

object GroupTiming:

  /**
   * The group's observations aren't timed relative to one another, though
   * `nights` may limit the nights on which they complete.
   */
  final case class NoTiming(
    nights: GroupNights
  ) extends GroupTiming derives Eq

  object NoTiming:
    val nights: Lens[NoTiming, GroupNights] = Focus[NoTiming](_.nights)

  /**
   * Each observation after the first starts at least `minimumInterval` and at
   * most `maximumInterval` after the one before it started, and no earlier
   * than that one completes.  It is measured from the actual start, even a
   * late one, so a late observation delays the rest.
   *
   * A missed interval makes the group unschedulable until it is waived only
   * when `strict` is set.  Otherwise it is reported and the group carries on.
   */
  final case class Cadence(
    strict:          Boolean,
    minimumInterval: TimeSpan,
    maximumInterval: Option[TimeSpan],
    nights:          GroupNights
  ) extends GroupTiming derives Eq

  object Cadence:
    val strict: Lens[Cadence, Boolean]                   = Focus[Cadence](_.strict)
    val minimumInterval: Lens[Cadence, TimeSpan]         = Focus[Cadence](_.minimumInterval)
    val maximumInterval: Lens[Cadence, Option[TimeSpan]] = Focus[Cadence](_.maximumInterval)
    val nights: Lens[Cadence, GroupNights]               = Focus[Cadence](_.nights)

  /**
   * Each observation after the first starts as soon as possible after the one
   * before it completes, with nothing in between, and all of them complete on
   * one observing night.  It has no night limit of its own, since it always
   * means one night.
   *
   * The gap before an observation runs until it starts, so it includes the
   * observation's setup, and the longest gap allowed depends on the setup's
   * estimated time.
   *
   * A sequence broken by another observation, or by too long a gap, makes the
   * group unschedulable until it is waived only when `strict` is set.
   * Otherwise it is reported and the group carries on.  A sequence split
   * across nights always makes the group unschedulable until it is waived.
   */
  final case class Consecutive(
    strict: Boolean
  ) extends GroupTiming derives Eq

  object Consecutive:
    val strict: Lens[Consecutive, Boolean] = Focus[Consecutive](_.strict)

  /** No timing, on any night. */
  val Default: GroupTiming =
    NoTiming(GroupNights.AnyNight)

  val noTiming: Prism[GroupTiming, NoTiming]       = GenPrism[GroupTiming, NoTiming]
  val cadence: Prism[GroupTiming, Cadence]         = GenPrism[GroupTiming, Cadence]
  val consecutive: Prism[GroupTiming, Consecutive] = GenPrism[GroupTiming, Consecutive]
