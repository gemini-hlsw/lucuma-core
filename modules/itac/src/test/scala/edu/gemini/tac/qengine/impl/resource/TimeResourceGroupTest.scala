// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package edu.gemini.tac.qengine.impl.resource

import cats.data.NonEmptyList
import cats.syntax.all.*
import edu.gemini.tac.qengine.ItacSuite
import edu.gemini.tac.qengine.api.config.TimeRestriction
import edu.gemini.tac.qengine.impl.block.Block
import edu.gemini.tac.qengine.log.RejectRestrictedBin
import edu.gemini.tac.qengine.p1.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.Half
import lucuma.core.enums.ScienceBand
import lucuma.core.enums.Site
import lucuma.core.enums.SkyBackground
import lucuma.core.enums.TimeAccountingCategory
import lucuma.core.enums.WaterVapor
import lucuma.core.model.Allocation
import lucuma.core.model.CloudExtinction
import lucuma.core.model.ConstraintSet
import lucuma.core.model.ElevationRange
import lucuma.core.model.ImageQuality
import lucuma.core.model.IntCentiPercent
import lucuma.core.model.ProposalReference
import lucuma.core.model.Semester
import lucuma.core.model.Semester.YearInt
import lucuma.core.util.Enumerated
import lucuma.core.util.TimeSpan
import lucuma.core.enums.AltairMode

class CompositeTimeRestrictionResourceTest extends ItacSuite {
  import TimeAccountingCategory.US
  val TimeAccountingCategorys = Enumerated[TimeAccountingCategory].all

  private val alloc  = Allocation(US, ScienceBand.Band1, TimeSpan.fromHoursBounded(10))
  private val target = ItacTarget(0, 0) // not used
  private def conds(wv: WaterVapor) =
    ConstraintSet(ImageQuality.Preset.TwoPointZero, CloudExtinction.Preset.ThreePointZero, SkyBackground.Bright, wv, ElevationRange.ByAirMass.Default)

  private val wvBin  = TimeRestriction("WV", IntCentiPercent.unsafeFromPercent(10)) {
    (_, obs, _) => obs.constraintSet.waterVapor <= WaterVapor.Dry
  }

  private val lgsBin = TimeRestriction("lgs", TimeSpan.fromHoursBounded(1)) {
    (_, obs, _) => obs.altairMode.isDefined
  }

  // 10% of 10 hours = 1 hr = 60 min
  private val resWV60min  = TimeRestrictionResource(wvBin, TimeSpan.fromHoursBounded(10))
  private val resLgs60min = TimeRestrictionResource(lgsBin)

  private val lst = List(resWV60min, resLgs60min)
  private val grp = new CompositeTimeRestrictionResource(lst)

  private def mkProp(wv: WaterVapor, lgs: Boolean): ProposalShard =
    val am = if lgs then Some(AltairMode.Lgs) else None
    val p = Proposal.forTesting(ProposalReference(Semester(YearInt.unsafeFrom(2026), Half.A), PosInt.unsafeFrom(1)), NonEmptyList.one(alloc), groupTree = GroupTree.from(ItacObservation(target, conds(wv), TimeSpan.fromHoursBounded(10), altairMode = am)))
    p.shardFor(Site.GN, alloc.category, alloc.scienceBand)

  test("testReserveWv") {
    val prop  = mkProp(WaterVapor.VeryDry, lgs = false)  // matches WV limit, not LGS limit
    val block = Block(prop, prop.observations.head, TimeSpan.fromMinutesBounded(15))

    grp.reserve(block, Fixture.emptyQueue) match {
      case Right(newGrp) => {
        val res1 = newGrp.lst.head
        val res2 = newGrp.lst.tail.head

        assertEquals(TimeSpan.fromMinutesBounded(45), res1.remaining)
        assertEquals(TimeSpan.fromMinutesBounded(60), res2.remaining)
      }
      case _ => fail("failed")
    }
  }

  test("testReserveLgs") {
    val prop  = mkProp(WaterVapor.Median, lgs = true) // matches LGS limit, not WV limit
    val block = Block(prop, prop.observations.head, TimeSpan.fromMinutesBounded(15))

    grp.reserve(block, Fixture.emptyQueue) match {
      case Right(newGrp) => {
        val res1 = newGrp.lst.head
        val res2 = newGrp.lst.tail.head

        assertEquals(TimeSpan.fromMinutesBounded(60), res1.remaining)
        assertEquals(TimeSpan.fromMinutesBounded(45), res2.remaining)
      }
      case _ => fail("failed")
    }
  }

  test("testReserveBoth") {
    val prop  = mkProp(WaterVapor.VeryDry, lgs = true) // matches WV and LGS
    val block = Block(prop, prop.observations.head, TimeSpan.fromMinutesBounded(15))

    grp.reserve(block, Fixture.emptyQueue) match {
      case Right(newGrp) => {
        val res1 = newGrp.lst.head
        val res2 = newGrp.lst.tail.head

        assertEquals(TimeSpan.fromMinutesBounded(45), res1.remaining)
        assertEquals(TimeSpan.fromMinutesBounded(45), res2.remaining)
      }
      case _ => fail("failed")
    }
  }

  test("testFailWv") {
    val prop  = mkProp(WaterVapor.VeryDry, lgs = false)  // matches WV limit, not LGS limit
    val block = Block(prop, prop.observations.head, TimeSpan.fromMinutesBounded(61))

    grp.reserve(block, Fixture.emptyQueue) match {
      case Left(msg: RejectRestrictedBin) => // ok
      case _ => fail("failed")
    }
  }

  test("testFailLgs") {
    val prop  = mkProp(WaterVapor.Median, lgs = true)  // matches LGS, not WV
    val block = Block(prop, prop.observations.head, TimeSpan.fromMinutesBounded(61))

    grp.reserve(block, Fixture.emptyQueue) match {
      case Left(msg: RejectRestrictedBin) => // ok
      case _ => fail("failed")
    }
  }

  test("testNoMatch") {
    val prop  = mkProp(WaterVapor.Median, lgs = false)  // matches LGS, not WV

    // no match so it doesn't matter that we try to reserve too much
    val block = Block(prop, prop.observations.head, TimeSpan.fromMinutesBounded(61))

    grp.reserve(block, Fixture.emptyQueue) match {
      case Right(newGrp) => {
        val res1 = newGrp.lst.head
        val res2 = newGrp.lst.tail.head

        assertEquals(TimeSpan.fromMinutesBounded(60), res1.remaining)
        assertEquals(TimeSpan.fromMinutesBounded(60), res2.remaining)
      }
      case _ => fail("failed")
    }
  }
}