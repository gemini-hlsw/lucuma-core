// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package edu.gemini.tac.qengine.p1

import cats.kernel.Order
import cats.syntax.all.*
import lucuma.core.data.Metadata
import lucuma.core.enums.ScienceBand
import lucuma.core.enums.Site
import lucuma.core.enums.TimeAccountingCategory
import lucuma.core.enums.TooActivation
import lucuma.core.model.Allocation
import lucuma.core.model.ProposalReference
import lucuma.core.util.TimeSpan
import eu.timepit.refined.types.numeric.PosBigDecimal

/**
 * The slice of a proposal relevant to a specific site and allocation, with observations filtered
 * by site and time-scaled by the allocation size.
 */
class ProposalShard(
  val parentProposal: Proposal,
  val site: Site,
  val allocation: Allocation,
):
  opaque type Observation <: ItacObservation.Scaled = ItacObservation.Scaled

  export parentProposal.tpe

  def ranking: PosBigDecimal =
    parentProposal.rankings.getOrElse(allocation.category, PosBigDecimal.unsafeFrom(99))

  val reference: ProposalShard.Reference =
    ProposalShard.Reference(
      parentProposal.reference,
      allocation.category,
      allocation.scienceBand,
      site
    )

  def maxTooActivation: TooActivation =
    parentProposal.maxTooActivation

  /** 
   * Empty if the allocation is empty, otherwise all observations observable at `site`, scaled to
   * the allocation.
   */
  val observations: List[Observation] =
    if allocation.duration.isEmpty then Nil
    else parentProposal.itacObservationsScaledForSiteAndBand(site, allocation.scienceBand)(using Metadata.placeholder)

  def isEmpty: Boolean =
    observations.isEmpty

  def nonEmpty: Boolean =
    !isEmpty

  override def toString =
    s"ProposalShard($parentProposal, $site, $allocation)"

object ProposalShard:
  case class Reference(
    parentReference: ProposalReference, 
    category: TimeAccountingCategory,
    band: ScienceBand,
    site: Site
  ):
    override def toString(): String =
      s"${parentReference.label} ($category/$band/$site)"
    
  object Reference:
    given Order[Reference] =
      Order.by: r => 
        (r.parentReference, r.category, r.band, r.site)