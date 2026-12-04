// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.enums

import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegInt
import lucuma.core.geom.OffsetGenerator
import lucuma.core.math.Offset
import lucuma.core.math.syntax.bigDecimal.*
import lucuma.core.refined.auto.*
import lucuma.core.util.Display
import lucuma.core.util.Enumerated

/**
 * Common interface for an instrument's imaging offset presets.
 * A preset only supplies values for the existing uniform offset generators.
 * Two presets may supply equal values.
 */
sealed trait ImagingOffsetPreset:
  def tag: String
  def description: String
  def objectOffsets: OffsetGenerator.Uniform
  def skyOffsets: Option[OffsetGenerator.Uniform]

  /** Number of sky positions, zero when the preset has no sky pattern. */
  def skyCount: NonNegInt =
    if skyOffsets.isDefined then ImagingOffsetPreset.SkyCount else 0.refined

object ImagingOffsetPreset:
  val SkyCount: NonNegInt = 9.refined

  private[enums] def uniform(a: (Int, Int), b: (Int, Int)): OffsetGenerator.Uniform =
    OffsetGenerator.Uniform(
      Offset(BigDecimal(a._1).pArcsec, BigDecimal(a._2).qArcsec),
      Offset(BigDecimal(b._1).pArcsec, BigDecimal(b._2).qArcsec)
    )

  private[enums] val Sky: Option[OffsetGenerator.Uniform] =
    uniform((240, 240), (300, 300)).some

import ImagingOffsetPreset.*

/**
 * Enumerated type for the GNIRS imaging offset presets.
 *
 * @param fieldShape the filter field shape the object pattern was sized for, if any
 */
enum GnirsImagingOffsetPreset(
  val tag:           String,
  val description:   String,
  val objectOffsets: OffsetGenerator.Uniform,
  val skyOffsets:    Option[OffsetGenerator.Uniform],
  val fieldShape:    Option[GnirsFieldShape]
) extends ImagingOffsetPreset derives Enumerated, Display:
  case PointSourceCircular    extends GnirsImagingOffsetPreset("point_source_circular",    "Point source, circular filter",    uniform((0, -3), (6, 3)),  none, GnirsFieldShape.Circular.some)
  case PointSourceKeyhole     extends GnirsImagingOffsetPreset("point_source_keyhole",     "Point source, keyhole filter",     uniform((0, -5), (10, 5)), none, GnirsFieldShape.Keyhole.some)
  case ExtendedSourceCircular extends GnirsImagingOffsetPreset("extended_source_circular", "Extended source, circular filter", uniform((0, -3), (6, 3)),  Sky,  GnirsFieldShape.Circular.some)
  case ExtendedSourceKeyhole  extends GnirsImagingOffsetPreset("extended_source_keyhole",  "Extended source, keyhole filter",  uniform((0, -5), (10, 5)), Sky,  GnirsFieldShape.Keyhole.some)
  case StandardStar           extends GnirsImagingOffsetPreset("standard_star",            "Standard star",                    uniform((0, -3), (6, 3)),  none, none)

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
  val objectOffsets: OffsetGenerator.Uniform,
  val skyOffsets:    Option[OffsetGenerator.Uniform]
) extends ImagingOffsetPreset derives Enumerated, Display:
  case PointSource    extends Flamingos2ImagingOffsetPreset("point_source",    "Point source",    uniform((-15, -15), (15, 15)), none)
  case ExtendedSource extends Flamingos2ImagingOffsetPreset("extended_source", "Extended source", uniform((-10, -10), (10, 10)), Sky)
  case PreImaging     extends Flamingos2ImagingOffsetPreset("pre_imaging",     "Pre-imaging",     uniform((-15, -15), (15, 15)), none)
