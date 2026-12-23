// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.syntax

import eu.timepit.refined.types.numeric.PosLong
import lucuma.core.model.Attachment
import lucuma.core.model.CallForProposals
import lucuma.core.model.ConfigurationRequest
import lucuma.core.model.ExecutionEvent
import lucuma.core.model.Group
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.ProgramNote
import lucuma.core.model.ProgramUser
import lucuma.core.model.StandardRole
import lucuma.core.model.Target
import lucuma.core.model.User
import lucuma.core.model.Visit
import lucuma.core.model.group.GroupConstraintWaiver
import lucuma.core.model.sequence.Dataset

/** Builds ids from positive literals, for example `1L.obsId` or `0x2aL.groupId`. */
trait ids:
  extension (inline l: Long)
    private inline def pos: PosLong =
      inline if l > 0L then PosLong.unsafeFrom(l)
      else scala.compiletime.error("Ids must be positive.")

    inline def attachmentId: Attachment.Id                     = Attachment.Id(pos)
    inline def callForProposalsId: CallForProposals.Id         = CallForProposals.Id(pos)
    inline def configurationRequestId: ConfigurationRequest.Id = ConfigurationRequest.Id(pos)
    inline def datasetId: Dataset.Id                           = Dataset.Id(pos)
    inline def executionEventId: ExecutionEvent.Id             = ExecutionEvent.Id(pos)
    inline def groupId: Group.Id                               = Group.Id(pos)
    inline def obsId: Observation.Id                           = Observation.Id(pos)
    inline def programId: Program.Id                           = Program.Id(pos)
    inline def programNoteId: ProgramNote.Id                   = ProgramNote.Id(pos)
    inline def programUserId: ProgramUser.Id                   = ProgramUser.Id(pos)
    inline def roleId: StandardRole.Id                         = StandardRole.Id(pos)
    inline def targetId: Target.Id                             = Target.Id(pos)
    inline def userId: User.Id                                 = User.Id(pos)
    inline def visitId: Visit.Id                               = Visit.Id(pos)
    inline def waiverId: GroupConstraintWaiver.Id              = GroupConstraintWaiver.Id(pos)

object ids extends ids
