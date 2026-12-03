// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package itac.operation

import cats.effect.ExitCode
import cats.implicits._
import itac.Workspace
import itac.Operation
import itac.util.TargetDuplicationChecker
import cats.effect.Sync
import edu.gemini.tac.qengine.p1.Proposal
import itac.util.Colors
import lucuma.core.math.Angle
import lucuma.core.math.RightAscension
import lucuma.core.math.Declination
import org.typelevel.log4cats.Logger

object Duplicates:

  def apply[F[_]: Sync](
    tolerance:      Angle
  ): Operation[F] =
    new Operation[F]:

      def printTarget(key: TargetDuplicationChecker.ClusterKey)(member: TargetDuplicationChecker.ClusterMember): Unit =
        val target = member.itacTarget
        val ra     = RightAscension.fromStringHMS.reverseGet(target.ra)
        val dec    = Declination.fromStringSignedDMS.reverseGet(target.dec)
        println(f"${key.proposalReference.label}%-15s  ${key.programReference.label}%-15s ${key.piName.take(15)}%-20s  ${member.mode.tag.take(20)}%-20s  $ra%16s $dec%16s")

      def checkForDuplicates(proposals: List[Proposal]): F[Unit] = 
        val tdc  = new TargetDuplicationChecker(proposals, tolerance)
        val dups = tdc.allClusters
        Sync[F].delay {
            println()
            println(s"${Colors.BOLD}Target Duplication Report (tolerance ${Angle.fromStringDMS.reverseGet(tolerance)})${Colors.RESET}")
            println()
            println(s"${Colors.BOLD}Reference        Program ID      PI                    Observing Mode         Coordinates                      ${Colors.RESET}")
                                  //US-2020B-154     GS-2020B-Q-220  Kim                   GMOS-S Longslit B600   20:50:18.088800 317:40:52.896000 
        } *> dups.traverse_{ ds =>
          Sync[F].delay {
            ds.foreach { case (p, nec) =>
              nec.toList.foreach(printTarget(p))
            }
            println()
          }
        }

      def run(ws: Workspace[F], log: Logger[F]): F[ExitCode] =
        ws.proposals.flatMap: ps =>
          checkForDuplicates(ps).as(ExitCode.Success)
  


