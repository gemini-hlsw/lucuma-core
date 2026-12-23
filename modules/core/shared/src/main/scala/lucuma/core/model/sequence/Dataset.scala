// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.sequence

import cats.Order
import cats.Show
import cats.syntax.foldable.*
import cats.syntax.option.*
import cats.syntax.traverse.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.Site
import lucuma.core.refined.auto.*
import lucuma.core.util.WithGid
import monocle.Prism
import org.typelevel.cats.time.*

import java.time.LocalDate
import java.time.format.DateTimeFormatter
import scala.util.control.Exception.allCatch
import scala.util.matching.Regex

object Dataset extends WithGid('d'.refined) {

  // N.B., This conforms to today's filename but I'm not confident it will
  // remain unchanged.

  /**
   * Dataset filename of the pattern [NS]YYYYMMDDS####[_###].fits. The
   * optional suffix numbers the files an instrument writes for a single
   * exposure (e.g. one per channel per integration for SCORPIO).
   */
  case class Filename private (
    site:      Site,
    localDate: LocalDate,
    index:     PosInt,
    suffix:    Option[PosInt]
  ):

    def format: String =
      val sfx = suffix.foldMap(n => f"_${n.value}%03d")
      f"${Filename.parseSiteChar(site)}${Filename.DateFormatter.format(localDate)}S${index.value}%04d$sfx.fits"

  object Filename {

    def from(
      site:      Site,
      localDate: LocalDate,
      index:     PosInt,
      suffix:    Option[PosInt] = none
    ): Option[Filename] =
      Option.when(localDate.getYear >= 0 && localDate.getYear <= 9999)(Filename(site, localDate, index, suffix))

    private val DateFormatter: DateTimeFormatter =
      DateTimeFormatter.ofPattern("uuuuMMdd")

    private val parseSiteChar: Site => Char = {
      case Site.GN => 'N'
      case Site.GS => 'S'
    }

    given Order[Filename] =
      Order.by(a => (a.site, a.localDate, a.index, a.suffix))

    given Show[Filename] =
      Show.show[Filename](_.format)

    private val FilenamePattern: Regex =
      raw"([NS])(\d{8})S(\d{4}\d*)(?:_(\d{3}\d*))?\.fits".r

    private val parseSite: String => Option[Site] = {
      case "N" => Site.GN.some
      case "S" => Site.GS.some
      case _   => none
    }

    val parse: String => Option[Filename] = {
      case FilenamePattern(site, date, index, suffix) =>
        def posInt(n: String): Option[PosInt] =
          n.toIntOption.flatMap(i => PosInt.from(i).toOption)

        for {
          s <- parseSite(site)
          d <- allCatch.opt(LocalDate.parse(date, DateFormatter))
          i <- posInt(index)
          x <- Option(suffix).traverse(posInt)
          f <- from(s, d, i, x)
        } yield f

      case _                                          =>
        none
    }

    val FromString: Prism[String, Filename] =
      Prism(parse)(_.format)

  }

}

