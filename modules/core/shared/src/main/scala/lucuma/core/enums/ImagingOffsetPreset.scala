// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.enums

import cats.syntax.all.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.geom.OffsetGenerator
import lucuma.core.math.Offset
import lucuma.core.math.syntax.bigDecimal.*
import lucuma.core.math.syntax.int.*
import lucuma.core.model.sequence.imaging.Pattern
import lucuma.core.model.sequence.imaging.PatternGenerator
import lucuma.core.model.sequence.imaging.Segment
import lucuma.core.util.Display
import lucuma.core.util.Enumerated

/**
 * Common interface for an instrument's imaging offset presets.
 * A preset is a named offset pattern of fixed grids: every object position
 * of the grid, then every sky position when there is a sky grid, repeated.
 */
sealed trait ImagingOffsetPreset:
  def tag: String
  def description: String
  def pattern: Pattern

object ImagingOffsetPreset:
  // Seeds do not move a fixed grid and an empty guide state means the default one.
  private def values(p: Pattern) =
    (
      p.generators.map:
        case c: PatternGenerator.Computed => c.copy(seed = 0L)
        case g                            => g
      ,
      p.segments.map(s => (s.generatorIdx, s.purpose, s.guideState, s.count))
    )

  /** The preset whose values equal the given pattern; none means a custom pattern. */
  def matching[P <: ImagingOffsetPreset: Enumerated](pattern: Pattern): Option[P] =
    Enumerated[P].all.find(p => values(p.pattern) === values(pattern))

  // A square grid in rings order: the center first when the size is odd.
  private[enums] def grid(size: Int, step: Int, center: (Int, Int)): OffsetGenerator.FixedGrid =
    OffsetGenerator.FixedGrid(
      OffsetGenerator.FixedGrid.Size.unsafeFrom(size),
      OffsetGenerator.FixedGrid.Size.unsafeFrom(size),
      step.arcsec,
      step.arcsec,
      Offset(BigDecimal(center._1).pArcsec, BigDecimal(center._2).qArcsec)
    )

  private[enums] val Sky: Option[OffsetGenerator.FixedGrid] =
    grid(3, 30, (270, 270)).some

  private[enums] def repeating(obj: OffsetGenerator.FixedGrid, sky: Option[OffsetGenerator.FixedGrid]): Pattern =
    val grids = obj :: sky.toList
    Pattern
      .from(
        grids.map(PatternGenerator.Computed(_, 0L, none)),
        grids.zipWithIndex.map: (g, i) =>
          Segment(i, if i === 0 then OffsetPurpose.Object else OffsetPurpose.Sky, none, PosInt.unsafeFrom(g.positions.length).some)
      )
      .fold(sys.error, identity)

import ImagingOffsetPreset.*

/**
 * Enumerated type for the GNIRS imaging offset presets.
 *
 * @param fieldShape the filter field shape the object pattern was sized for, if any
 */
enum GnirsImagingOffsetPreset(
  val tag:         String,
  val description: String,
  val pattern:     Pattern,
  val fieldShape:  Option[GnirsFieldShape]
) extends ImagingOffsetPreset derives Enumerated, Display:
  case PointSourceCircular    extends GnirsImagingOffsetPreset("point_source_circular",    "Point source, circular filter",    repeating(grid(3, 3, (3, 0)), none), GnirsFieldShape.Circular.some)
  case PointSourceKeyhole     extends GnirsImagingOffsetPreset("point_source_keyhole",     "Point source, keyhole filter",     repeating(grid(3, 5, (5, 0)), none), GnirsFieldShape.Keyhole.some)
  case ExtendedSourceCircular extends GnirsImagingOffsetPreset("extended_source_circular", "Extended source, circular filter", repeating(grid(3, 3, (3, 0)), Sky),  GnirsFieldShape.Circular.some)
  case ExtendedSourceKeyhole  extends GnirsImagingOffsetPreset("extended_source_keyhole",  "Extended source, keyhole filter",  repeating(grid(3, 5, (5, 0)), Sky),  GnirsFieldShape.Keyhole.some)
  case StandardStar           extends GnirsImagingOffsetPreset("standard_star",            "Standard star",                    repeating(grid(2, 6, (3, 0)), none), none)

  /** True when the pattern was sized for the keyhole but some filter only sees the circular field. */
  def exceedsFieldOf(filters: Iterable[GnirsFilter]): Boolean =
    fieldShape.contains_(GnirsFieldShape.Keyhole) &&
      filters.exists(_.fieldShape === GnirsFieldShape.Circular)

/**
 * Enumerated type for the Flamingos2 imaging offset presets.
 */
enum Flamingos2ImagingOffsetPreset(
  val tag:         String,
  val description: String,
  val pattern:     Pattern
) extends ImagingOffsetPreset derives Enumerated, Display:
  case PointSource    extends Flamingos2ImagingOffsetPreset("point_source",    "Point source",    repeating(grid(3, 15, (0, 0)), none))
  case ExtendedSource extends Flamingos2ImagingOffsetPreset("extended_source", "Extended source", repeating(grid(3, 10, (0, 0)), Sky))
