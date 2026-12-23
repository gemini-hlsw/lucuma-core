// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package itac
package operation

import cats.effect.*
import cats.implicits.*
import edu.gemini.tac.qengine.impl.QueueEngine3
import itac.util.Colors
import lucuma.core.data.PerSite
import lucuma.core.enums.DaytimeCalibrationObservingModeType
import lucuma.core.enums.ExchangeObservingModeType
import lucuma.core.enums.FacilityObservingModeType
import lucuma.core.enums.ScienceBand
import lucuma.core.enums.Site
import lucuma.core.enums.TooActivation
import lucuma.core.enums.VisitorObservingModeType
import lucuma.core.util.Enumerated
import org.typelevel.log4cats.Logger

import java.nio.file.Path

object ChartData {

  def apply[F[_]: Sync](
    qe:             QueueEngine3.type,
    site:           Site,
    siteConfig:     PerSite[Path],
  ): Operation[F] =
    new AbstractQueueOperation[F](qe, siteConfig) {

      def run(ws: Workspace[F], log: Logger[F]): F[ExitCode] =
        computeQueue(ws).flatMap { case (_, qc) =>
          Sync[F].delay {

            def hoursByRAandInstrument(band: ScienceBand): Map[(String, Int), Double] =
              qc.queues(site)(band).toList.foldMap { s =>

                val os        = s.observations
                val awarded   = s.allocation.duration.toHours
                val estimated = os.foldMap(_.time.toHours)
                val ratio     = awarded / estimated

                os.foldMap { o =>
                  val scaledTime = o.time.toHours * ratio
                  val hour       = if s.parentProposal.maxTooActivation != TooActivation.None then -1 else o.itacTarget.ra.toHourAngle.toDoubleDegrees.toInt //; case _ => o.target.ra.toHr.mag.toInt }
                  val instrument = o.mode match
                      case m: FacilityObservingModeType           => m.instrument.shortName
                      case m: VisitorObservingModeType            => m.instrument.shortName
                      case m: ExchangeObservingModeType           => m.tag
                      case m: DaytimeCalibrationObservingModeType => "cal"

                  Map((instrument, hour) -> scaledTime.toDouble)
                }

              }

            println(s"""|
                        |${Colors.BOLD}Queue Chart Data${Colors.RESET}
                        |
                        |Instrument Time by Band and RA
                        |
                        |For each band, select and copy the following lines, then paste into a Google Sheet. A clipboard icon
                        |will appear, click it and select "Split text to columns", then click the chart icon (on the right side
                        |of the toolbar). Under Chart Type select the stacked column chart. Empty bands are omitted.
                        |""".stripMargin)

            for (b <- ScienceBand.values) {
              val map = hoursByRAandInstrument(b)
              if (map.nonEmpty) {
                println(s"\nBand ${b.intValue}:\n")
                println((-1 to 23).map(d => f"$d%7d").mkString("Hour        ", "", ""))
                for (i <- map.keys.map(_._1).toList.distinct.sorted) {
                  val times = (-1 to 23)
                    .map { h => map.getOrElse((i, h), 0.0) }
                    .map(d => f"$d%7.2f").mkString(i.padTo(12, ' '), "", "")
                  println(times)
                }
              }
            }

            println(s"""|
                        |Instrument Time Totals
                        |
                        |Select and copy the following lines, then paste into a Google Sheet. A clipboard icon will appear,
                        |click it and select "Split text to columns", then click the chart icon (on the right side of the
                        |toolbar). Under Chart Type select the pie chart.
                        |""".stripMargin)

            val all = Enumerated[ScienceBand].all.foldMap(hoursByRAandInstrument)
            for (i <- all.keys.map(_._1).toList.distinct.sorted) {
              val time = (-1 to 23).toList.foldMap { h => all.getOrElse((i, h), 0.0) }
              println(f"${i}%-12s $time%7.2f")
            }

            println()
            ExitCode.Success
          }

        }

  }

}


