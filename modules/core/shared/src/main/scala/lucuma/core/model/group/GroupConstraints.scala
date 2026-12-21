// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.group

import cats.Eq
import cats.derived.*
import cats.syntax.eq.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.numeric.PosShort
import lucuma.core.enums.GroupConstraintsType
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
   * order.  `timing` says when they are observed relative to one another, and
   * on which nights.
   */
  final case class And(
    ordered: Boolean,
    timing:  GroupTiming
  ) extends GroupConstraints derives Eq

  object And:
    val Default: And =
      And(false, GroupTiming.Default)

    val ordered: Lens[And, Boolean]    = Focus[And](_.ordered)
    val timing: Lens[And, GroupTiming] = Focus[And](_.timing)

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
