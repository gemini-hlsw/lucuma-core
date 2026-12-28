// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model.sequence.imaging

import cats.Eq
import cats.data.NonEmptyList
import cats.derived.*
import cats.syntax.all.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.core.geom.OffsetGenerator
import lucuma.core.model.sequence.TelescopeConfig

/** Says where positions are. */
enum PatternGenerator derives Eq:

  /** The base position for an object segment, no positions for a sky segment. */
  case NoOffsets

  /** An explicit list that wraps. Each row has its own guide state. */
  case Enumerated(values: NonEmptyList[TelescopeConfig])

  /**
   * Computed positions. With `fixedCount` exactly that many are generated and
   * they wrap, otherwise as many as the whole sequence needs.
   */
  case Computed(generator: OffsetGenerator, seed: Long, fixedCount: Option[PosInt])

/**
 * A number of positions taken from one generator as object or sky.
 *
 * @param generatorIdx index of the generator in the pattern's list
 * @param purpose      whether the positions are used on the object or on sky
 * @param guiding      guide state of the positions; when empty, guided on the
 *                     object and unguided on the sky
 * @param count        how many positions to take; when empty, as many as the
 *                     filter's exposures need
 * @param exposuresPerOffset exposures at each position; when empty, the
 *                     observation's on the object and one on the sky
 */
case class Segment(
  generatorIdx:       Int,
  purpose:            OffsetPurpose,
  guiding:            Option[StepGuideState],
  count:              Option[PosInt],
  exposuresPerOffset: Option[PosInt] = none
) derives Eq:

  def isObject: Boolean = purpose === OffsetPurpose.Object
  def isSky: Boolean    = purpose === OffsetPurpose.Sky
  def isAll: Boolean    = count.isEmpty

  def guideState: StepGuideState =
    guiding.getOrElse(if isObject then StepGuideState.Enabled else StepGuideState.Disabled)

/**
 * Generators and the ordered segments that draw from them. Built with
 * `Pattern.from`, which checks the segments against the generators.
 */
sealed trait Pattern:

  /** Where positions come from. A segment refers to one by its index. */
  def generators: NonEmptyList[PatternGenerator]

  /** What is taken from the generators, in sequence order. */
  def segments: NonEmptyList[Segment]

object Pattern:

  /**
   * Segments that each take a number of positions. The cycle repeats until
   * every filter has its object exposures.
   *
   * @param generators where positions come from
   * @param segments   the cycle; at least one of them is an object segment
   */
  sealed abstract case class Repeating(
    generators: NonEmptyList[PatternGenerator],
    segments:   NonEmptyList[Segment]
  ) extends Pattern

  /**
   * One object segment that supplies all the object positions, with sky
   * around it. It runs once.
   *
   * @param generators where positions come from
   * @param before     sky segments taken before the object
   * @param all        the object segment, which has no count
   * @param after      sky segments taken after the object
   */
  sealed abstract case class SinglePass(
    generators: NonEmptyList[PatternGenerator],
    before:     List[Segment],
    all:        Segment,
    after:      List[Segment]
  ) extends Pattern:
    def segments: NonEmptyList[Segment] =
      NonEmptyList.ofInitLast(before, all).concat(after)

  given Eq[Pattern] = Eq.by(p => (p.generators, p.segments))

  /** Object exposures at the base position, as many as needed. */
  val Default: Pattern =
    new SinglePass(
      NonEmptyList.one(PatternGenerator.NoOffsets),
      Nil,
      Segment(0, OffsetPurpose.Object, none, none),
      Nil
    ) {}

  /**
   * The sky count of the shapes that existed before patterns: every object
   * position of generator 0 alone (a count of 0), or bracketed by the same
   * number of positions of the equal sky generators 1 and 2. Stored hashes
   * depend on the answer.
   *
   * @tparam G the caller's generator type
   * @param generator the generator at an index of the pattern's list
   */
  def skyBracket[G: Eq](generator: Int => G, segments: NonEmptyList[Segment]): Option[NonNegInt] =
    def default(s: Segment): Boolean     =
      s.guiding.forall(_ === s.copy(guiding = none).guideState) && s.exposuresPerOffset.isEmpty
    def all(s: Segment): Boolean         = s.isObject && s.isAll && s.generatorIdx === 0 && default(s)
    def sky(s: Segment, g: Int): Boolean = s.isSky && s.generatorIdx === g && default(s)

    segments.toList match
      case List(a) if all(a) =>
        NonNegInt.MinValue.some
      case List(b, a, c) if sky(b, 1) && all(a) && sky(c, 2) && b.count === c.count && generator(1) === generator(2) =>
        b.count.map(n => NonNegInt.unsafeFrom(n.value))
      case _ =>
        none

  def from(generators: List[PatternGenerator], segments: List[Segment]): Either[String, Pattern] =
    def isEnumerated(s: Segment): Boolean =
      generators.lift(s.generatorIdx).exists:
        case PatternGenerator.Enumerated(_) => true
        case _                              => false

    def shape(gs: NonEmptyList[PatternGenerator], ss: NonEmptyList[Segment]): Either[String, Pattern] =
      segments.span(!_.isAll) match
        case (_, Nil)                                                     =>
          (new Repeating(gs, ss) {}).asRight
        case (_, _ :: after) if after.exists(_.isAll)                     =>
          "Only one segment may take all the positions.".asLeft
        case (_, all :: _) if all.isSky                                   =>
          "Only an object segment may take all the positions.".asLeft
        case (before, _ :: after) if (before ++ after).exists(_.isObject) =>
          "When a segment takes all the positions, every other segment must be sky.".asLeft
        case (before, all :: after)                                       =>
          (new SinglePass(gs, before, all, after) {}).asRight

    for
      gs <- NonEmptyList.fromList(generators).toRight("A pattern needs at least one generator.")
      ss <- NonEmptyList.fromList(segments).toRight("A pattern needs at least one segment.")
      _  <- Either.raiseUnless(segments.exists(_.isObject))("A pattern needs at least one object segment.")
      _  <- segments.traverse_ : s =>
              Either.raiseUnless(generators.isDefinedAt(s.generatorIdx))(s"There is no generator ${s.generatorIdx}.")
      _  <- Either.raiseUnless(segments.forall(s => !isEnumerated(s) || s.guiding.isEmpty)):
              "A segment on an explicit list of positions uses the guide state of each position."
      p  <- shape(gs, ss)
    yield p
