// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package itac
package operation

import cats.effect.*
import cats.implicits.*
import edu.gemini.tac.qengine.impl.QueueEngine3
import itac.util.Colors
import lucuma.core.data.PerSite
import lucuma.core.enums.ScienceBand
import org.typelevel.log4cats.Logger

import java.nio.file.Path

object Modes {

  def apply[F[_]: Sync](
    qe:             QueueEngine3.type,
    siteConfig:     PerSite[Path],
  ): Operation[F] =
    new AbstractQueueOperation[F](qe, siteConfig) {

      def run(ws: Workspace[F], log: Logger[F]): F[ExitCode] =
        ws.commonConfig.map(_.semester).flatMap { sem =>
          computeQueue(ws).flatMap { case (_, qc) =>
            qc.queues.mapWithSite((a, b) => (a, b)).traverse: (site, f) =>
              Sync[F].delay {
                println(s"${Colors.BOLD}Blueprint Report for ${site}-${sem}.${Colors.RESET}")
                ScienceBand.values.foreach { qb =>
                  println(s"\n${Colors.BOLD}The following proposals were accepted for Band ${qb.intValue}${Colors.RESET}\n")
                  val color =
                  qb match {
                    case ScienceBand.Band1 => Colors.YELLOW
                    case ScienceBand.Band2 => Colors.GREEN
                    case ScienceBand.Band3 => Colors.BLUE
                    case ScienceBand.Band4 => Colors.RED
                  }
                  f(qb).toList.foreach: ps =>
                    println(f"${color}${ps.ranking.value}%5.1f ${ps.reference}%-15s ${ps.parentProposal.piName}%-20s ${ps.allocation.duration.toHours}%5.1f h  ${ps.parentProposal.programReference.label}${Colors.RESET}")
                    val bps =  ps.observations.map(_.mode.tag).distinct
                    bps.foreach { bp => println(s"        $bp") }
                    println()
                }
              }    
          }        
        }.as(ExitCode.Success)

    }

}