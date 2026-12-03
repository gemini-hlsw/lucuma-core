// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.sequence.gmos

import cats.Eq
import cats.derived.*
import cats.syntax.all.*
import lucuma.core.enums.GmosNorthFpu
import lucuma.core.enums.GmosNorthIfuFpu
import lucuma.core.enums.GmosSouthFpu
import lucuma.core.enums.GmosSouthIfuFpu
import lucuma.core.enums.Site
import lucuma.core.math.Angle
import monocle.Prism

/** A GMOS IFU focal plane unit of either site. */
enum GmosIfuFpu derives Eq:
  case North(value: GmosNorthIfuFpu)
  case South(value: GmosSouthIfuFpu)

  def fold[A](north: GmosNorthIfuFpu => A, south: GmosSouthIfuFpu => A): A =
    this match
      case North(value) => north(value)
      case South(value) => south(value)

  def site: Site =
    fold(_ => Site.GN, _ => Site.GS)

  def fpu: Either[GmosNorthFpu, GmosSouthFpu] =
    fold(_.fpu.asLeft, _.fpu.asRight)

  def fieldWidth: Angle =
    fold(_.fieldWidth, _.fieldWidth)

  /** Only South has nod & shuffle units, the only ones without a sky field. */
  def hasSkyField: Boolean =
    fold(_ => true, _.hasSkyField)

object GmosIfuFpu:

  /** @group Optics */
  val north: Prism[GmosIfuFpu, GmosNorthIfuFpu] =
    Prism[GmosIfuFpu, GmosNorthIfuFpu](_.fold(_.some, _ => none))(North(_))

  /** @group Optics */
  val south: Prism[GmosIfuFpu, GmosSouthIfuFpu] =
    Prism[GmosIfuFpu, GmosSouthIfuFpu](_.fold(_ => none, _.some))(South(_))
