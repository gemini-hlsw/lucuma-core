// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.enums

import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegInt
import lucuma.core.geom.OffsetGenerator
import lucuma.core.math.Offset
import lucuma.core.math.syntax.bigDecimal.*
import lucuma.core.math.syntax.int.*
import lucuma.core.util.Display
import lucuma.core.util.Enumerated

/**
 * Common interface for an instrument's imaging offset presets.
 * A preset only supplies values for the fixed grid offset generator.
 */
sealed trait ImagingOffsetPreset:
  def tag: String
  def description: String
  def objectOffsets: OffsetGenerator.FixedGrid
  def skyOffsets: Option[OffsetGenerator.FixedGrid]

  /** Number of sky positions, zero when the preset has no sky pattern. */
  def skyCount: NonNegInt =
    NonNegInt.unsafeFrom(skyOffsets.foldMap(_.positions.length))

object ImagingOffsetPreset:
  /** The preset whose values equal the given offsets; none means custom offsets. */
  def matching[P <: ImagingOffsetPreset: Enumerated](
    objectOffsets: OffsetGenerator,
    skyOffsets:    Option[OffsetGenerator]
  ): Option[P] =
    Enumerated[P].all.find: p =>
      (p.objectOffsets: OffsetGenerator) === objectOffsets && p.skyOffsets.widen[OffsetGenerator] === skyOffsets

  // A 3x3 includes its center so that it has nine positions.
  private[enums] def grid(shape: FixedGridShape, step: Int, center: (Int, Int)): OffsetGenerator.FixedGrid =
    OffsetGenerator.FixedGrid(
      shape,
      step.arcsec,
      step.arcsec,
      Offset(BigDecimal(center._1).pArcsec, BigDecimal(center._2).qArcsec),
      includeCenter = shape === FixedGridShape.ThreeByThree
    )

  private[enums] val Sky: Option[OffsetGenerator.FixedGrid] =
    grid(FixedGridShape.ThreeByThree, 30, (270, 270)).some

import FixedGridShape.*
import ImagingOffsetPreset.*

/**
 * Enumerated type for the GNIRS imaging offset presets.
 *
 * @param fieldShape the filter field shape the object pattern was sized for, if any
 */
enum GnirsImagingOffsetPreset(
  val tag:           String,
  val description:   String,
  val objectOffsets: OffsetGenerator.FixedGrid,
  val skyOffsets:    Option[OffsetGenerator.FixedGrid],
  val fieldShape:    Option[GnirsFieldShape]
) extends ImagingOffsetPreset derives Enumerated, Display:
  case PointSourceCircular    extends GnirsImagingOffsetPreset("point_source_circular",    "Point source, circular filter",    grid(ThreeByThree, 3, (3, 0)), none, GnirsFieldShape.Circular.some)
  case PointSourceKeyhole     extends GnirsImagingOffsetPreset("point_source_keyhole",     "Point source, keyhole filter",     grid(ThreeByThree, 5, (5, 0)), none, GnirsFieldShape.Keyhole.some)
  case ExtendedSourceCircular extends GnirsImagingOffsetPreset("extended_source_circular", "Extended source, circular filter", grid(ThreeByThree, 3, (3, 0)), Sky,  GnirsFieldShape.Circular.some)
  case ExtendedSourceKeyhole  extends GnirsImagingOffsetPreset("extended_source_keyhole",  "Extended source, keyhole filter",  grid(ThreeByThree, 5, (5, 0)), Sky,  GnirsFieldShape.Keyhole.some)
  case StandardStar           extends GnirsImagingOffsetPreset("standard_star",            "Standard star",                    grid(TwoByTwo,     6, (3, 0)), none, none)

  /** True when the pattern was sized for the keyhole but some filter only sees the circular field. */
  def exceedsFieldOf(filters: Iterable[GnirsFilter]): Boolean =
    fieldShape.contains_(GnirsFieldShape.Keyhole) &&
      filters.exists(_.fieldShape === GnirsFieldShape.Circular)

/**
 * Enumerated type for the Flamingos2 imaging offset presets.
 */
enum Flamingos2ImagingOffsetPreset(
  val tag:           String,
  val description:   String,
  val objectOffsets: OffsetGenerator.FixedGrid,
  val skyOffsets:    Option[OffsetGenerator.FixedGrid]
) extends ImagingOffsetPreset derives Enumerated, Display:
  case PointSource    extends Flamingos2ImagingOffsetPreset("point_source",    "Point source",    grid(ThreeByThree, 15, (0, 0)), none)
  case ExtendedSource extends Flamingos2ImagingOffsetPreset("extended_source", "Extended source", grid(ThreeByThree, 10, (0, 0)), Sky)
