// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma
package core
package enums

import lucuma.core.util.Enumerated

/** The order in which the positions of a fixed grid are taken. */
enum FixedGridOrder(val tag: String) derives Enumerated:

  /**
   * Each layer of the grid from the inside outward, clockwise on the sky plot
   * from its largest p and q corner. A layer one cell thick is a line, taken
   * from its largest p or q end.
   */
  case Rings extends FixedGridOrder("rings")

  /** Row by row from the largest p and q corner, turning round on every row. */
  case Serpentine extends FixedGridOrder("serpentine")

  /** The rings order rearranged so that the first positions already cover the grid. */
  case Even extends FixedGridOrder("even")
