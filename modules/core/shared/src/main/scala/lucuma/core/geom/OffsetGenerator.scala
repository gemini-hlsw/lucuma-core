// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.geom

import cats.Eq
import cats.Monad
import cats.data.NonEmptyList
import cats.derived.*
import cats.effect.std.Random as CatsRandom
import cats.syntax.applicative.*
import cats.syntax.eq.*
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import cats.syntax.option.*
import cats.syntax.traverse.*
import eu.timepit.refined.api.Refined
import eu.timepit.refined.api.RefinedTypeOps
import eu.timepit.refined.cats.*
import eu.timepit.refined.numeric.Interval
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.FixedGridOrder
import lucuma.core.enums.RandomOffsetShape
import lucuma.core.geom.OffsetGenerator as OffsetGeneratorImpl
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import monocle.Lens
import monocle.Optional
import monocle.Prism
import monocle.macros.GenLens
import monocle.macros.GenPrism

import scala.math.Pi
import scala.math.ceil
import scala.math.cos
import scala.math.hypot
import scala.math.sin
import scala.math.sqrt

sealed trait OffsetGenerator {
  def generate[F[_]: {Monad, CatsRandom as R}](count: PosInt): F[NonEmptyList[Offset]]
}

object OffsetGenerator {

  /**
   * Generates a random pattern of offsets.
   * Square: creates a grid of side `size` and randomly places points near each
   * grid element, in shuffled order.
   * Circle: jitters a Fermat spiral of diameter `size`, ordered so that the
   * first few offsets already cover the circle.
   */
  case class Random(
    size:   Angle,
    center: Offset = Offset.Zero,
    shape:  RandomOffsetShape = RandomOffsetShape.Square
  ) extends OffsetGenerator derives Eq {
    /**
     * Generates a grid pattern of offsets.
     */
    private def grid(nx: PosInt, ny: PosInt, dp: Angle, dq: Angle, center: Offset): NonEmptyList[Offset] = {
      val pStart = -(nx.value - 1) / 2.0
      val qStart = (ny.value - 1) / 2.0

      val offsets =
        for
          j <- 0 until ny.value
          i <- 0 until nx.value
        yield
          val pOffset = dp * (pStart + i)
          val qOffset = dq * (qStart - j)
          center + Offset(pOffset.p, qOffset.q)

      // can't be empty as nx and ny are 1 or more
      NonEmptyList.fromListUnsafe(offsets.toList)
    }

    def generate[F[_]: {Monad, CatsRandom as R}](count: PosInt): F[NonEmptyList[Offset]] =
      shape match
        case RandomOffsetShape.Square => square(count)
        case RandomOffsetShape.Circle => circle(count)

    private def circle[F[_]: {Monad, CatsRandom as R}](count: PosInt): F[NonEmptyList[Offset]] = {
      val n         = count.value
      val radius    = Angle.signedDecimalArcseconds.get(size).toDouble.abs / 2.0
      val a         = radius / sqrt(n.toDouble)
      // 0.4 of the spacing: each spiral point covers an area of πa²
      val maxJitter = 0.4 * a * sqrt(Pi)
      val θ         = 137.50776.toRadians // golden angle

      for
        φ       <- R.nextDouble.map(_ * 2.0 * Pi)
        jitters <- List.fill(n)(R.nextDouble.flatMap(x => R.nextDouble.map(y => (x, y)))).sequence
      yield
        val points =
          jitters.zipWithIndex.toVector.map:
            case ((jp, jq), i) =>
              val r0      = a * sqrt(i.toDouble)
              val p       = r0 * cos(i * θ + φ) + (2.0 * jp - 1.0) * maxJitter
              val q       = r0 * sin(i * θ + φ) + (2.0 * jq - 1.0) * maxJitter
              val r       = hypot(p, q)
              val reflect = if r > radius then (2.0 * radius - r) / r else 1.0
              (p * reflect, q * reflect)

        val offsets = points.map: (p, q) =>
          Offset(Angle.fromDoubleArcseconds(p).p, Angle.fromDoubleArcseconds(q).q)
        // ordered on whole microarcseconds so that the JVM and JS agree
        val µas     = offsets.map: o =>
          val (p, q) = Offset.signedMicroarcseconds.get(o)
          (p.toDouble, q.toDouble)

        NonEmptyList.fromListUnsafe:
          OffsetGeneratorImpl.greedyMeanDistanceOrder(µas).map(i => center + offsets(i))
    }

    private def square[F[_]: {Monad, CatsRandom as R}](count: PosInt): F[NonEmptyList[Offset]] = {
      val n           = PosInt.unsafeFrom(ceil(sqrt(count.value.toDouble)).toInt)
      val d           = size * (1.0 / n.value.toDouble)
      val jitterScale = d * 0.5
      val gridPoints  = grid(n, n, d, d, center)

      def randomized =
        gridPoints.traverse: point =>
          for
            pJitter <- R.nextDouble.map(x => jitterScale * (2.0 * x - 1.0))
            qJitter <- R.nextDouble.map(x => jitterScale * (2.0 * x - 1.0))
          yield point + Offset(pJitter.p, qJitter.q)

      for
        randomizedPoints <- randomized
        shuffled         <- R.shuffleList(randomizedPoints.toList)
      yield NonEmptyList.fromListUnsafe(shuffled.take(count.value))
    }
  }

  object Random {
    val size: Lens[Random, Angle]              = GenLens[Random](_.size)
    val center: Lens[Random, Offset]           = GenLens[Random](_.center)
    val shape: Lens[Random, RandomOffsetShape] = GenLens[Random](_.shape)
  }

  /**
   * Generates a Fermat spiral pattern of offsets.
   * Uses the golden angle for optimal packing. The center comes first, then
   * the offsets in an order that covers the circle evenly from the start.
   */
  case class Spiral(size:   Angle, center: Offset = Offset.Zero) extends OffsetGenerator derives Eq {
    def generate[F[_]: {Monad, CatsRandom as R}](count: PosInt): F[NonEmptyList[Offset]] = {
      val θ = Angle.fromDoubleDegrees(137.50776)  // golden angle

      val offsets = R.nextDouble.map(x => Angle.fromDoubleRadians(x * 2.0 * Pi)).map: φ =>
        // Calculate scale factor
        val arcsecs = Angle.signedDecimalArcseconds.get(size).toDouble
        val α = arcsecs / 2.0 / sqrt(count.value.toDouble)

        (0 until count.value).map: n =>
          val sqrtN = sqrt(n.toDouble)
          val angle = θ * n.toDouble + φ
          val p = α * sqrtN * angle.cos
          val q = α * sqrtN * angle.sin

          center + Offset(Angle.fromDoubleArcseconds(p).p, Angle.fromDoubleArcseconds(q).q)

      offsets.map: o =>
        // ordered on whole microarcseconds so that the JVM and JS agree
        val µas = o.map: x =>
          val (p, q) = Offset.signedMicroarcseconds.get(x)
          (p.toDouble, q.toDouble)

        NonEmptyList.fromListUnsafe(OffsetGeneratorImpl.greedyMeanDistanceOrder(µas).map(o))
    }
  }

  object Spiral {
    val size: Lens[Spiral, Angle]     = GenLens[Spiral](_.size)
    val center: Lens[Spiral, Offset]   = GenLens[Spiral](_.center)
  }

  /**
   * Attempts to spread offsets uniformly, roughly matching the aspect ratio of
   * the bounding region.
   *
   * @param cornerA one corner of the bounding region
   * @param cornerB other corner of the bounding region
   */
  case class Uniform(cornerA: Offset, cornerB: Offset) extends OffsetGenerator derives Eq {
    def generate[F[_]: {Monad, CatsRandom as R}](count: PosInt): F[NonEmptyList[Offset]] = {
      val w = (cornerA.p.toSignedDecimalArcseconds - cornerB.p.toSignedDecimalArcseconds).abs
      val h = (cornerA.q.toSignedDecimalArcseconds - cornerB.q.toSignedDecimalArcseconds).abs

      val (rows, cols) =
        if h <= 0.000001 then  // 1 microarcsecond, the min angle resolution
          (1, count.value)
        else
          val aspectRatio = w / h
          val cols0 = 1 max Math.sqrt(count.value * aspectRatio.doubleValue).round.toInt
          val rows  = 1 max (count.value.toDouble / cols0).ceil.toInt
          val cols  = (count.value.toDouble / rows).ceil.toInt
          (rows, cols)

      val stepP = if cols <= 2 then w else w / (cols - 1) // arcseconds
      val stepQ = if rows <= 2 then h else h / (rows - 1) // arcseconds

      val p0 = cornerA.p.toSignedDecimalArcseconds max cornerB.p.toSignedDecimalArcseconds  // p increases to the left
      val q0 = cornerA.q.toSignedDecimalArcseconds max cornerB.q.toSignedDecimalArcseconds  // q increases to the top
      val o  = Offset.signedDecimalArcseconds.reverseGet((p0, q0))

      val offsets =
        (0 until rows).toList.flatMap: r =>
          (0 until cols).toList.map: c =>
            o + Offset.signedDecimalArcseconds.reverseGet(-stepP * c, -stepQ * r)

      NonEmptyList.fromListUnsafe(offsets.take(count.value)).pure[F]
    }
  }

  object Uniform {
    val cornerA: Lens[Uniform, Offset] = GenLens[Uniform](_.cornerA)
    val cornerB: Lens[Uniform, Offset] = GenLens[Uniform](_.cornerB)
  }

  /**
   * A fixed grid of `rows` × `columns` positions spaced by `stepP` and `stepQ`
   * around `center`. Steps are used as magnitudes. With an even number of
   * rows or columns an odd number of microarcseconds in a step leaves the grid
   * half a microarcsecond off `center`.
   *
   * `addCenter` puts `center` first as an extra position. It is always false
   * when rows and columns are both odd, as the center is a grid position then.
   *
   * `order` says in which order the positions are taken, see [[FixedGridOrder]].
   */
  case class FixedGrid private (
    rows:      FixedGrid.Size,
    columns:   FixedGrid.Size,
    stepP:     Angle,
    stepQ:     Angle,
    center:    Offset,
    addCenter: Boolean,
    order:     FixedGridOrder
  ) extends OffsetGenerator derives Eq:

    private def holdsCenter: Boolean =
      rows.value % 2 === 1 && columns.value % 2 === 1

    private def normalized: FixedGrid =
      if addCenter && holdsCenter then copy(addCenter = false) else this

    lazy val positions: NonEmptyList[Offset] = {
      // Whole microarcseconds so neighbours differ by exactly one step.
      val dp = Angle.signedMicroarcseconds.get(stepP).abs
      val dq = Angle.signedMicroarcseconds.get(stepQ).abs
      val p0 = dp * (columns.value - 1) / 2
      val q0 = dq * (rows.value - 1) / 2

      def at(cells: List[(Int, Int)]): Vector[(Long, Long)] =
        // A derived decoder can skip apply, so the center is checked here too.
        (Option.when(addCenter && !holdsCenter)((0L, 0L)).toList ++ cells.map((c, r) => (p0 - dp * c, q0 - dq * r))).toVector

      val µas = order match
        case FixedGridOrder.Rings      => at(FixedGrid.rings(rows.value, columns.value))
        case FixedGridOrder.Serpentine => at(FixedGrid.serpentine(rows.value, columns.value))
        case FixedGridOrder.Even       =>
          val ps = at(FixedGrid.rings(rows.value, columns.value))
          OffsetGeneratorImpl.greedyMeanDistanceOrder(ps.map((p, q) => (p.toDouble, q.toDouble))).toVector.map(ps)

      NonEmptyList.fromListUnsafe(µas.toList.map(center + Offset.signedMicroarcseconds.reverseGet(_)))
    }

    def generate[F[_]: {Monad, CatsRandom}](count: PosInt): F[NonEmptyList[Offset]] =
      NonEmptyList.fromListUnsafe(
        LazyList.continually(positions.toList).flatten.take(count.value).toList
      ).pure[F]

  object FixedGrid:
    type Size = Int Refined Interval.Closed[1, 100]
    object Size extends RefinedTypeOps.Numeric[Size, Int]

    def apply(
      rows:      Size,
      columns:   Size,
      stepP:     Angle,
      stepQ:     Angle,
      center:    Offset = Offset.Zero,
      addCenter: Boolean = false,
      order:     FixedGridOrder = FixedGridOrder.Rings
    ): FixedGrid =
      new FixedGrid(rows, columns, stepP, stepQ, center, addCenter, order).normalized

    // Cells are (column, row); column 0 is the largest p, row 0 the largest q.
    private def rings(rows: Int, columns: Int): List[(Int, Int)] =
      (((rows min columns) - 1) / 2 to 0 by -1).toList.flatMap: k =>
        val (c0, c1, r0, r1) = (k, columns - 1 - k, k, rows - 1 - k)
        if r0 === r1 then (c0 to c1).map((_, r0))
        else if c0 === c1 then (r0 to r1).map((c0, _))
        else
          (c0 to c1).map((_, r0)) ++
            (r0 + 1 to r1).map((c1, _)) ++
            (c1 - 1 to c0 by -1).map((_, r1)) ++
            (r1 - 1 to r0 + 1 by -1).map((c0, _))

    private def serpentine(rows: Int, columns: Int): List[(Int, Int)] =
      (0 until rows).toList.flatMap: r =>
        val cs = (0 until columns).toList
        (if r % 2 === 0 then cs else cs.reverse).map((_, r))

    // The setters keep addCenter false on a grid that holds its center.
    val rows: Lens[FixedGrid, Size]            = Lens[FixedGrid, Size](_.rows)(a => _.copy(rows = a).normalized)
    val columns: Lens[FixedGrid, Size]         = Lens[FixedGrid, Size](_.columns)(a => _.copy(columns = a).normalized)
    val addCenter: Lens[FixedGrid, Boolean]    = Lens[FixedGrid, Boolean](_.addCenter)(a => _.copy(addCenter = a).normalized)
    val stepP: Lens[FixedGrid, Angle]          = GenLens[FixedGrid](_.stepP)
    val stepQ: Lens[FixedGrid, Angle]          = GenLens[FixedGrid](_.stepQ)
    val center: Lens[FixedGrid, Offset]        = GenLens[FixedGrid](_.center)
    val order: Lens[FixedGrid, FixedGridOrder] = GenLens[FixedGrid](_.order)

  /**
   * Orders points so that the first few already cover the pattern evenly.
   * Starts with the first point, then repeatedly takes the point that leaves
   * the others, on average, closest to a point already taken. Returns indices.
   * That is O(n³), so past `GreedyOrderLimit` points it takes instead the point
   * farthest from those already taken, which is O(n²).
   */
  private[geom] def greedyMeanDistanceOrder(points: IndexedSeq[(Double, Double)]): List[Int] =
    val n = points.length
    // sqrt and not hypot: it is correctly rounded on both the JVM and JS
    def distance(i: Int, j: Int): Double =
      val dp = points(i)._1 - points(j)._1
      val dq = points(i)._2 - points(j)._2
      sqrt(dp * dp + dq * dq)

    if n == 0 then Nil
    else if n > GreedyOrderLimit then farthestPointOrder(n, distance)
    else
      val dist  = Array.tabulate(n, n)(distance)
      val near  = dist(0).clone()
      val taken = new Array[Boolean](n)
      val order = List.newBuilder[Int]
      taken(0) = true
      order += 0
      for _ <- 1 until n do
        val totals = Array.tabulate(n): c =>
          if taken(c) then Double.PositiveInfinity
          else
            var sum = 0.0
            var j   = 0
            while j < n do
              sum += near(j) min dist(c)(j)
              j += 1
            sum
        val best   = totals.min
        // rounding in the sums must not decide ties
        val i      = totals.indexWhere(_ <= best + 1e-9 * best.abs)
        taken(i) = true
        order += i
        for j <- 0 until n do near(j) = near(j) min dist(i)(j)
      order.result()

  private[geom] val GreedyOrderLimit: Int = 500

  // Ties go to the lowest index.
  private def farthestPointOrder(n: Int, distance: (Int, Int) => Double): List[Int] =
    val near  = Array.tabulate(n)(distance(0, _))
    val taken = new Array[Boolean](n)
    val order = List.newBuilder[Int]
    taken(0) = true
    order += 0
    for _ <- 1 until n do
      var i = -1
      var j = 0
      while j < n do
        if !taken(j) && (i < 0 || near(j) > near(i)) then i = j
        j += 1
      taken(i) = true
      order += i
      j = 0
      while j < n do
        near(j) = near(j) min distance(i, j)
        j += 1
    order.result()

  val random: Prism[OffsetGenerator, Random]       = GenPrism[OffsetGenerator, Random]
  val spiral: Prism[OffsetGenerator, Spiral]       = GenPrism[OffsetGenerator, Spiral]
  val uniform: Prism[OffsetGenerator, Uniform]     = GenPrism[OffsetGenerator, Uniform]
  val fixedGrid: Prism[OffsetGenerator, FixedGrid] = GenPrism[OffsetGenerator, FixedGrid]

  val cornerA: Optional[OffsetGenerator, Offset] = uniform.andThen(Uniform.cornerA)
  val cornerB: Optional[OffsetGenerator, Offset] = uniform.andThen(Uniform.cornerB)

  val size: Optional[OffsetGenerator, Angle] =
    Optional.apply[OffsetGenerator, Angle] {
      case Random(s, _, _) => s.some
      case Spiral(s, _)    => s.some
      case _               => none
    } { s => o =>
      o match
        case r @ Random(_, _, _) => r.copy(size = s)
        case Spiral(_, c)        => Spiral(s, c)
        case i                   => i
    }

  val center: Optional[OffsetGenerator, Offset] =
    Optional.apply[OffsetGenerator, Offset] {
      case Random(center = c)    => c.some
      case Spiral(center = c)    => c.some
      case FixedGrid(center = c) => c.some
      case _                     => none
    } { c => o =>
      o match
        case r: Random                 => r.copy(center = c)
        case Spiral(s, _)              => Spiral(s, c)
        case g: FixedGrid              => FixedGrid.center.replace(c)(g)
        case i                         => i
    }

  given Eq[OffsetGenerator] with
    def eqv(x: OffsetGenerator, y: OffsetGenerator): Boolean =
      (x, y) match
        case (a @ Random(_, _, _),       b @ Random(_, _, _))       => a === b
        case (a @ Spiral(_, _),          b @ Spiral(_, _))          => a === b
        case (a @ Uniform(_, _),         b @ Uniform(_, _))         => a === b
        case (a: FixedGrid,              b: FixedGrid)              => a === b
        case _                                                      => false

}
