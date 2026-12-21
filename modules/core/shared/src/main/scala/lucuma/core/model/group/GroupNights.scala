// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.group

import cats.Eq
import cats.derived.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.numeric.PosShort
import lucuma.core.enums.GroupNightsType
import monocle.Focus
import monocle.Lens
import monocle.Prism
import monocle.macros.GenPrism

/**
 * The nights on which an AND group's observations may complete.
 *
 * A violation of a limit always makes the group unschedulable until it is waived.
 */
sealed trait GroupNights derives Eq:
  def nightsType: GroupNightsType =
    this match
      case GroupNights.AnyNight       => GroupNightsType.AnyNight
      case GroupNights.SameNight      => GroupNightsType.SameNight
      case GroupNights.PerNight(_, _) => GroupNightsType.PerNight

object GroupNights:

  /** The observations may complete on any night: there is no limit. */
  case object AnyNight extends GroupNights

  /** Every observation completes on one observing night. */
  case object SameNight extends GroupNights

  /**
   * On any night when at least one of the group's observations completes, at
   * least `minimum` and at most `maximum` of them do.  Nights with no
   * completions are unconstrained.  A minimum of one limits nothing, so it
   * means something only along with a maximum.
   */
  final case class PerNight(
    minimum: PosShort,
    maximum: Option[PosShort]
  ) extends GroupNights derives Eq

  object PerNight:
    /** The minimum when none is given, which limits nothing. */
    val DefaultMinimum: PosShort =
      PosShort.unsafeFrom(1)

    val minimum: Lens[PerNight, PosShort]         = Focus[PerNight](_.minimum)
    val maximum: Lens[PerNight, Option[PosShort]] = Focus[PerNight](_.maximum)

  val perNight: Prism[GroupNights, PerNight] = GenPrism[GroupNights, PerNight]
