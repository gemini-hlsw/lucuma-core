// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.enums

import lucuma.core.util.Enumerated

/**
 * A kind of violation of a group's constraints, which, unless waived, means the
 * group can no longer be completed.  A particular violation, with where in the
 * group it happened, is a `lucuma.core.model.group.GroupConstraintViolation`.
 */
enum GroupConstraintViolationCode(val tag: String) derives Enumerated:

  /**
   * In an ordered group, an element completed before an earlier one.
   */
  case Order                 extends GroupConstraintViolationCode("order")

  /**
   * An element started before a cadence's minimum interval had passed since
   * the previous one started.
   */
  case MinimumInterval       extends GroupConstraintViolationCode("minimum_interval")

  /**
   * An element started after a cadence's maximum interval had passed since the
   * previous one started, or the maximum interval has passed since the last
   * start without another.
   */
  case MaximumInterval       extends GroupConstraintViolationCode("maximum_interval")

  /**
   * A consecutive group's sequence was broken: another observation came
   * between two of its elements, or too long passed after one completed before
   * the next started.
   */
  case Consecutive           extends GroupConstraintViolationCode("consecutive")

  /**
   * In a same-night or consecutive group, completions fell on different nights,
   * or the night of the completions ends (or ends before the minimum interval
   * passes) with elements still to observe.
   */
  case SameNight             extends GroupConstraintViolationCode("same_night")

  /**
   * A night on which at least one counted observation completed ended with
   * fewer than the group's minimum observations per night.
   */
  case ObservationsPerNightMinimum extends GroupConstraintViolationCode("observations_per_night_minimum")

  /**
   * More than the group's maximum observations per night completed on a
   * single night.
   */
  case ObservationsPerNightMaximum extends GroupConstraintViolationCode("observations_per_night_maximum")

  /**
   * A group with a cadence, consecutive timing or a night limit has
   * observations at more than one site.
   */
  case MultipleSites         extends GroupConstraintViolationCode("multiple_sites")

  /**
   * An element of an AND group was rejected in QA (an observation whose QA
   * state is usable or fail, or a subgroup whose elements were all rejected),
   * so it can never count as complete.
   */
  case RejectedElement       extends GroupConstraintViolationCode("rejected_element")

  /**
   * Too few viable (not inactive, nor rejected) elements remain to reach an OR
   * group's minimum.
   */
  case InsufficientElements  extends GroupConstraintViolationCode("insufficient_elements")

  /**
   * A subgroup that the group needs can no longer be completed.
   */
  case SubgroupUnschedulable extends GroupConstraintViolationCode("subgroup_unschedulable")
