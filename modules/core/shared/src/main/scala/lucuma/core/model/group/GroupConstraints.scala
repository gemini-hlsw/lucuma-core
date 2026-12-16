// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.group

import cats.Eq
import cats.derived.*
import cats.syntax.eq.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.numeric.PosShort
import lucuma.core.enums.GroupConstraintsType
import lucuma.core.util.TimeSpan
import monocle.Focus
import monocle.Lens
import monocle.Prism
import monocle.macros.GenPrism

/**
 * What a group requires of its elements.  An AND group requires all of them
 * and may constrain their timing.  An OR group requires `minimumRequired` of
 * them and nothing more.
 */
sealed trait GroupConstraints derives Eq:
  def fold[A](and: GroupConstraints.And => A, or: GroupConstraints.Or => A): A =
    this match
      case a: GroupConstraints.And => and(a)
      case o: GroupConstraints.Or  => or(o)

  def constraintsType: GroupConstraintsType =
    fold(_ => GroupConstraintsType.And, _ => GroupConstraintsType.Or)

  def isAnd: Boolean =
    constraintsType === GroupConstraintsType.And

  def isOr: Boolean =
    constraintsType === GroupConstraintsType.Or

object GroupConstraints:

  /**
   * An AND group's constraints.  An ordered group's elements must complete in
   * order.  Each element after the first must start no earlier than
   * `minimumInterval` after the one before it completes, and complete no
   * later than `maximumInterval` after it; a violation of either makes the
   * group unschedulable only when `strictIntervals` is set.  A same-night
   * group's elements must all complete on one night, and the per-night limits
   * bound how many complete on any night with completions.
   */
  final case class And(
    ordered:                     Boolean,
    minimumInterval:             Option[TimeSpan],
    maximumInterval:             Option[TimeSpan],
    strictIntervals:             Boolean,
    sameNight:                   Boolean,
    minimumObservationsPerNight: Option[PosShort],
    maximumObservationsPerNight: Option[PosShort]
  ) extends GroupConstraints derives Eq

  object And:
    val Default: And =
      And(false, None, None, false, false, None, None)

    val ordered: Lens[And, Boolean]                              = Focus[And](_.ordered)
    val minimumInterval: Lens[And, Option[TimeSpan]]             = Focus[And](_.minimumInterval)
    val maximumInterval: Lens[And, Option[TimeSpan]]             = Focus[And](_.maximumInterval)
    val strictIntervals: Lens[And, Boolean]                      = Focus[And](_.strictIntervals)
    val sameNight: Lens[And, Boolean]                            = Focus[And](_.sameNight)
    val minimumObservationsPerNight: Lens[And, Option[PosShort]] = Focus[And](_.minimumObservationsPerNight)
    val maximumObservationsPerNight: Lens[And, Option[PosShort]] = Focus[And](_.maximumObservationsPerNight)

  /** An OR group's constraints: how many of its elements it requires. */
  final case class Or(
    minimumRequired: PosShort
  ) extends GroupConstraints derives Eq

  object Or:
    val minimumRequired: Lens[Or, PosShort] = Focus[Or](_.minimumRequired)

  val Default: GroupConstraints =
    And.Default

  val and: Prism[GroupConstraints, And] = GenPrism[GroupConstraints, And]
  val or: Prism[GroupConstraints, Or]   = GenPrism[GroupConstraints, Or]
