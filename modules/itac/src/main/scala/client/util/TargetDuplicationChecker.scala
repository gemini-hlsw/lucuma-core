// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package itac.util

import cats.data.NonEmptyChain
import cats.implicits.*
import edu.gemini.tac.qengine.p1.ItacObservation
import edu.gemini.tac.qengine.p1.ItacTarget
import edu.gemini.tac.qengine.p1.Proposal
import lucuma.core.enums.ObservingModeType
import lucuma.core.math.Angle
import lucuma.core.math.Coordinates
import lucuma.core.model.ProgramReference
import lucuma.core.model.ProposalReference

import scala.collection.immutable.Queue

/**
 *
 * @param tolerance Allowed tolerance in angular separation between target coordinates (default is
 * one arcsecond).
 */
class TargetDuplicationChecker(proposals: List[Proposal], val tolerance: Angle = Angle.arcseconds.reverseGet(10)) {
  import TargetDuplicationChecker._

  // Sanity check
  assert(tolerance.toSignedDoubleDegrees >= 0.0, "Tolerance must be an angle within [0, 180)°")

  /** Are these the same coordinates within our tolerance? */
  def same(c1: Coordinates, c2: Coordinates): Boolean =
    c1.angularDistance(c2).toMicroarcseconds < tolerance.toMicroarcseconds

  /** Are these the same target within our tolerance? */
  def same(t1: ItacTarget, t2: ItacTarget): Boolean =
    same(t1.coords, t2.coords)

  /** Are these the same observation within our tolerance? */
  def same(o1: ItacObservation, o2: ItacObservation): Boolean =
    same(o1.itacTarget, o2.itacTarget)

  def same(ti1: TargetInfo, ti2: TargetInfo): Boolean =
    (ti1.mode == ti2.mode) && same(ti1.itacTarget, ti2.itacTarget)

  case class TargetInfo(proposalRef: ProposalReference, programRef: ProgramReference, piName: String, itacTarget: ItacTarget, mode: ObservingModeType) {
    def key: ClusterKey = ClusterKey(proposalRef, programRef, piName)
    def member: ClusterMember = ClusterMember(itacTarget, mode)
  }

  /**
   * A cluster of targets, grouped by NTAC reference, in which all edges in the minimal spanning
   * tree are <= `tolerance`.
   */
  type Cluster = Map[ClusterKey, NonEmptyChain[ClusterMember]]

  /**
   * Find the members of the cluster that includes the `target`, taken from the list of candidates,
   * which should *not* contain `target`. Returns the cluster (which may only include `target`) and
   * a list of non-members.
   */
  def clusterIncluding(target: TargetInfo, candidates: List[TargetInfo]): (Cluster, List[TargetInfo]) = {
    // breadth-first search
    def go(queue: Queue[TargetInfo], members: List[TargetInfo], candidates: List[TargetInfo]): (Cluster, List[TargetInfo]) = {
      if (queue.isEmpty) {
        // This means there are no more nodes to expand, so the cluster is closed and we're done.
        val cluster = members.foldMap(ti => Map(ti.key -> NonEmptyChain(ti.member)))
        (cluster, candidates)
      } else {
        //
        val (focus, queueʹ) = queue.dequeue
        val (neighbors, candidatesʹ) = candidates.partition(same(focus, _))
        go(queueʹ ++ neighbors, focus :: members, candidatesʹ)
      }
    }
    go(Queue(target), Nil, candidates)
  }

  def allClusters: List[Cluster] = {

    def go(infos: List[TargetInfo], accum: List[Cluster] = Nil): List[Cluster] =
      infos match {
        case Nil    => accum
        case h :: t =>
          val (cluster, nonMembers) = clusterIncluding(h, t)
          go(nonMembers, if (cluster.size > 1) cluster :: accum else accum)
      }

    val infos: List[TargetInfo] =
      for {
        p <- proposals
        x <- p.originalObsList.map(o => (o.itacTarget, o.mode)).distinct
        (t, b) = x
        if t.coords =!= Coordinates.Zero
      } yield TargetInfo(p.reference, p.programReference, p.piName, t, b)

    // Compute clusters and filter out those where they all have the same PI email.
    go(infos)
      // .filterNot(_.keySet.map(_.piName.email).size == 1)
      .filterNot(_.keySet.map(_.piName).size == 1) // TODO! use email here

  }

}

object TargetDuplicationChecker {
  final case class ClusterKey(proposalReference: ProposalReference, programReference: ProgramReference, piName: String)
  final case class ClusterMember(itacTarget: ItacTarget, mode: ObservingModeType) // !
}