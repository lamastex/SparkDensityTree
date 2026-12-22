/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * L0 of the L1MDE spines in Scala, NUMBERS AND ADDRESSES (* the L1MDE monograph, Sec. 3). Its specification is L1mdeNumbers.hs, read
 * name for name; the vectors of vectors/L0/ check it (L0VectorsSpec).
 *
 * ExactLabel.scala is NOT changed. Where a vector names it (its reference.scala), a function here is a typed entry into
 * it that first checks the refusals ExactLabel would throw on (C11, C12), so the spec tests ExactLabel itself:
 * Dyadic.sub, compare and floorScaled; java.lang.Math.ulp through Dyadic.of and log2OfPowerOfTwo (fromHull's route on a
 * zero width); ExactRootBox.fromHull, centred, centredK, commonAncestor, subBox and splitAxes; the labeller and
 * labelOfIndices. New code only where no Scala existed: the canonical form Dy, mul, mulPow2, rationalToDyadic,
 * Lem-CellIndex's display (cellIndexMod), labelCoords (the inverse of labelOfIndices), doubleFromBits (with BadBits
 * and NotFinite), codeTurns and isAncestorOrSelf (the L0 Fable's).
 *
 * ExactLabel takes doubles. An input that is no finite double is refused (NotADouble) where ExactLabel needs it as a
 * double. On a hull the two domains agree: L1mdeNumbers.rootBoxR and rootBoxRPlus refuse such a coordinate at any
 * width, as rootBoxHull does (the Fable's finding 3, decided). Only the POINT domain differs: labelAt takes any dyadic
 * in the Haskell and a double here. The centred root reads only floors and cell indices, so it takes any dyadic, as the
 * Haskell does.
 */
package l1mde.refined

/** L0's refusals: `kind` is L1mdeNumbers.NumRefusal's constructor and `render` its renderNumRefusal, word for word. */
sealed trait NumRefusal extends Product with Serializable {
  def render: String
  final def kind: String = productPrefix
}

object NumRefusal {
  final case class BadHeapCode(n: BigInt) extends NumRefusal { def render: String = s"a heap code is at least 1, got $n" }
  case object NoAxes extends NumRefusal { def render: String = "a box needs at least one axis" }
  case object NoPoints extends NumRefusal { def render: String = "the centred cube needs at least one point" }
  case object AxesMismatch extends NumRefusal { def render: String = "the axes disagree in number" }
  final case class HullInverted(j: Int) extends NumRefusal {
    def render: String = s"axis $j: the hull's maximum is below its minimum"
  }
  final case class NotADouble(d: Dy) extends NumRefusal {
    def render: String = s"${d.m} 2^${d.k} is no finite double (a zero width takes its ulp)"
  }
  case object DepthMismatch extends NumRefusal { def render: String = "a common ancestor needs two cells of one depth" }
  case object NotInRoot extends NumRefusal { def render: String = "the point lies outside the root box" }
  case object NeedOneBisection extends NumRefusal { def render: String = "Lem-CellIndex's display needs p >= 1" }
  case object UnalignedCorner extends NumRefusal {
    def render: String =
      "Lem-CellIndex's display needs a 2^(p - k) to be an integer (the corner on the grid of 2^(k - p))"
  }
  final case class OffGrid(i: Int, c: BigInt, n: Int) extends NumRefusal {
    def render: String = s"axis $i: the grid coordinate $c lies outside [0, 2^$n)"
  }
  final case class BadBits(b: BigInt) extends NumRefusal {
    def render: String = s"a double's bit pattern lies in [0, 2^64), got $b"
  }
  final case class NotFinite(b: BigInt) extends NumRefusal {
    def render: String = s"the bit pattern $b is an infinity or a NaN, no finite double"
  }
}

/** m 2^k in its one canonical form: m odd, or (m, k) = (0, 0) (vectors/README.md). Built only by Dy.of, so structural
  * equality is value equality (C10). */
sealed abstract case class Dy private (m: BigInt, k: Int)

object Dy {

  /** The readers' bound on an input exponent. Every exponent the operations below make from inputs (a sum of two, a
    * shift by 3, a significand's bit length added) stays below 2^22, far inside Int; Math.addExact guards it (C8). */
  val MaxExp: Int = 1 << 20

  /** Any m 2^k, in the canonical form. */
  def of(m: BigInt, k: Int): Dy =
    if (m.signum == 0) new Dy(BigInt(0), 0) {}
    else {
      val t = m.lowestSetBit
      new Dy(m >> t, Math.addExact(k, t)) {}
    }

  val Zero: Dy = of(BigInt(0), 0)

  /** ExactLabel's Dyadic (any c 2^e) in the canonical form, and back. */
  def fromExact(x: Dyadic): Dy = of(x.c, x.e)
  def toExact(d: Dy): Dyadic = Dyadic(d.m, d.k)
}

/** A cell's label: root 1, children 2v (the lower half) and 2v + 1. */
sealed abstract case class Heap private (v: BigInt) {
  def depth: Int = v.bitLength - 1
}

object Heap {
  def of(v: BigInt): Either[NumRefusal, Heap] =
    if (v >= 1) Right(new Heap(v) {}) else Left(NumRefusal.BadHeapCode(v))
}

/** prod_j [a_j, a_j + 2^(k_j)): corners and exponents, one per axis, d >= 1 (L1mdeNumbers.RootBox). */
sealed abstract case class Box private (corners: Vector[Dy], exponents: Vector[Int]) {
  def dim: Int = corners.length

  /** The same box as ExactLabel's ExactRootBox: corner_j = q_j 2^(c_j) with c_j <= k_j, as ExactRootBox.upper needs (it
    * shifts by k_j - c_j). */
  def exact: ExactRootBox = {
    val cs = corners.indices.map(j => math.min(corners(j).k, exponents(j))).toVector
    ExactRootBox(corners.indices.map(j => corners(j).m << (corners(j).k - cs(j))).toVector, cs, exponents)
  }
}

object Box {
  def of(corners: Vector[Dy], exponents: Vector[Int]): Either[NumRefusal, Box] =
    if (corners.isEmpty) Left(NumRefusal.NoAxes)
    else if (corners.length != exponents.length) Left(NumRefusal.AxesMismatch)
    else Right(new Box(corners, exponents) {})

  /** ExactLabel's box: its corners q 2^cornerExp in the canonical form, its side exponents. */
  def fromExact(rb: ExactRootBox): Box = new Box(rb.q.indices.map(j => Dy.fromExact(rb.corner(j))).toVector, rb.sideExp) {}
}

/** The three roots of the pipeline (ExactRootBox.rootOf's kinds), a sealed type at the edge (C13). */
sealed trait RootKind extends Product with Serializable
object RootKind {
  case object R extends RootKind
  case object RPlus extends RootKind
  case object Centred extends RootKind

  /** The vectors' and rootOf's names. */
  def parse(s: String): Option[RootKind] = s match {
    case "R" => Some(R)
    case "Rplus" => Some(RPlus)
    case "centred" => Some(Centred)
    case _ => None
  }
}

/** The centred root of Rmk-RootChoice: K, the cube C_K, the common ancestor A of the hull's corner units, A's box. */
final case class CentredRoot(k: Int, cube: Box, a: Heap, box: Box)

object L0 {
  import NumRefusal._

  def traverse[A, B](xs: Vector[A])(f: A => Either[NumRefusal, B]): Either[NumRefusal, Vector[B]] =
    xs.foldLeft[Either[NumRefusal, Vector[B]]](Right(Vector.empty)) { (acc, x) => acc.flatMap(bs => f(x).map(bs :+ _)) }

  // Dyadic numbers ----------------------------------------------------------------------------------------------------

  def neg(a: Dy): Dy = Dy.of(-a.m, a.k)

  /** a - b: ExactLabel's Dyadic.sub. */
  def sub(a: Dy, b: Dy): Dy = Dy.fromExact(Dyadic.sub(Dy.toExact(a), Dy.toExact(b)))

  /** a + b = a - (-b): ExactLabel's Dyadic.sub. */
  def add(a: Dy, b: Dy): Dy = sub(a, neg(b))

  /** a b (no Scala before). */
  def mul(a: Dy, b: Dy): Dy = Dy.of(a.m * b.m, Math.addExact(a.k, b.k))

  /** a 2^e (no Scala before). */
  def mulPow2(a: Dy, e: Int): Dy = if (a.m.signum == 0) Dy.Zero else Dy.of(a.m, Math.addExact(a.k, e))

  /** The greatest integer at most a: ExactLabel's Dyadic.floorScaled(_, 0). */
  def floor(a: Dy): BigInt = Dyadic.floorScaled(Dy.toExact(a), 0)

  /** The sign of a - b: ExactLabel's Dyadic.compare. */
  def compare(a: Dy, b: Dy): Int = Dyadic.compare(Dy.toExact(a), Dy.toExact(b))

  def pow2(e: Int): Dy = Dy.of(BigInt(1), e)

  /** num / den in lowest terms as a dyadic, None when its denominator is no power of two (no Scala before). den >= 1:
    * the reader refuses any other. */
  def rationalToDyadic(num: BigInt, den: BigInt): Option[Dy] = {
    require(den.signum > 0, s"rationalToDyadic: the denominator $den is at least 1")
    val g = num.gcd(den)
    val d = den / g
    if (d.bitCount == 1) Some(Dy.of(num / g, -(d.bitLength - 1))) else None
  }

  /** a is the value of a finite double: L1mdeNumbers.ulpExp's answered cases (at most 53 significant bits, no bit
    * below 2^-1074, no exponent above 1023, and a normal number's bits within its 53). */
  def isDouble(a: Dy): Boolean =
    a.m.signum == 0 || {
      val b = a.m.abs.bitLength
      val e = a.k + b - 1
      b <= 53 && a.k >= -1074 && e <= 1023 && (e < -1022 || a.k >= e - 52)
    }

  /** The finite double whose value is a. Exact: a's significand has at most 53 bits, so m.toDouble is exact, and scalb
    * of an exactly representable result only moves the exponent; the round trip through ExactLabel's Dyadic.of is
    * asserted. */
  def toDouble(a: Dy): Either[NumRefusal, Double] =
    if (!isDouble(a)) Left(NotADouble(a))
    else {
      val x = java.lang.Math.scalb(a.m.toDouble, a.k)
      assert(Dy.fromExact(Dyadic.of(x)) == a, s"toDouble: ${a.m} 2^${a.k} did not round-trip")
      Right(x)
    }

  /** The exponent of Java's Math.ulp of the double a, through ExactLabel's route (fromHull's on a zero width). */
  def ulpExp(a: Dy): Either[NumRefusal, Int] =
    toDouble(a).map(x => Dyadic.log2OfPowerOfTwo(Dyadic.of(java.lang.Math.ulp(x))))

  private val Patterns: BigInt = BigInt(1) << 64

  /** The finite double whose IEEE 754 binary64 bit pattern is b, as its dyadic: L1mdeNumbers.doubleFromBits through
    * ExactLabel's Dyadic.of on java.lang.Double.longBitsToDouble (no Scala before). Refused outside [0, 2^64) (the
    * Haskell's b is a Natural, so a negative b is refused the same way), then on the exponent field (bits 52 to 62) 2047,
    * both decided on the integer pattern; otherwise its low 64 bits (BigInteger.longValue: the same bits, signed) are a
    * finite double, converted exactly. No float decides. */
  def doubleFromBits(b: BigInt): Either[NumRefusal, Dy] =
    if (b.signum < 0 || b >= Patterns) Left(BadBits(b))
    else {
      val w = b.bigInteger.longValue
      if (((w >>> 52) & 0x7ffL) == 0x7ffL) Left(NotFinite(b))
      else Right(Dy.fromExact(Dyadic.of(java.lang.Double.longBitsToDouble(w))))
    }

  // Heap codes --------------------------------------------------------------------------------------------------------

  /** The deepest common ancestor of two cells of one depth: ExactLabel's ExactRootBox.commonAncestor. */
  def commonAncestor(a: Heap, b: Heap): Either[NumRefusal, Heap] =
    if (a.depth != b.depth) Left(DepthMismatch) else Heap.of(ExactRootBox.commonAncestor(a.v, b.v))

  /** u's turns from the root, the first turn first (true: right, the upper half): L1mdeNumbers.codeTurns (no Scala
    * before). Turn t (1-based) is bit depth - t of u, as labelCoords reads it. */
  def codeTurns(u: Heap): Vector[Boolean] = Vector.tabulate(u.depth)(t => u.v.testBit(u.depth - 1 - t))

  /** a is b or one of its ancestors (b's code shifted up to a's depth is a's): L1mdeNumbers.isAncestorOrSelf (no Scala
    * before). */
  def isAncestorOrSelf(a: Heap, b: Heap): Boolean = b.depth >= a.depth && (b.v >> (b.depth - a.depth)) == a.v

  // Root boxes --------------------------------------------------------------------------------------------------------

  /** Dfn-RootBoxR from the box hull (R+ of Rmk-Bursts with unitFloor): ExactLabel's ExactRootBox.fromHull. Refused as
    * L1mdeNumbers.rootBoxHull refuses, axis by axis in order (an inverted axis; a coordinate that is no double), then
    * no axis. */
  def rootBoxHull(unitFloor: Boolean, hull: Vector[(Dy, Dy)]): Either[NumRefusal, Box] = {
    def axisRefusal(j: Int): Option[NumRefusal] = {
      val (lo, hi) = hull(j)
      if (compare(hi, lo) < 0) Some(HullInverted(j))
      else if (!isDouble(lo)) Some(NotADouble(lo))
      else if (!isDouble(hi)) Some(NotADouble(hi))
      else None
    }
    hull.indices.iterator.map(axisRefusal).collectFirst { case Some(r) => r } match {
      case Some(r) => Left(r)
      case None if hull.isEmpty => Left(NoAxes)
      case None =>
        for {
          mins <- traverse(hull.map(_._1))(toDouble)
          maxs <- traverse(hull.map(_._2))(toDouble)
        } yield Box.fromExact(ExactRootBox.fromHull(mins.toArray, maxs.toArray, unitFloor))
    }
  }

  /** The centred root (Rmk-RootChoice; L1mdeNumbers.rootCentred; ExactRootBox.rootOf "centred" on doubles), from
    * ExactLabel's own parts, which read floors and indices only: the unit indices floor(x_j), K = centredK, C_K =
    * centred, A the common ancestor of the corner units' labels at the unit depth (labelOfIndices: on C_K a unit index u
    * is the cell index u + 2^K there), A's box = subBox(A). */
  def rootCentred(hull: Vector[(Dy, Dy)]): Either[NumRefusal, CentredRoot] =
    hull.indices.find(j => compare(hull(j)._2, hull(j)._1) < 0) match {
      case Some(j) => Left(HullInverted(j))
      case None if hull.isEmpty => Left(NoAxes)
      case None =>
        val lo = hull.map(h => floor(h._1))
        val hi = hull.map(h => floor(h._2))
        val k = ExactRootBox.centredK(lo, hi)
        val cube = ExactRootBox.centred(hull.length, k)
        val lb = cube.labeller(cube.unitDepth)
        val off = BigInt(1) << k
        val a = ExactRootBox.commonAncestor(lb.labelOfIndices(lo.map(_ + off).toArray), lb.labelOfIndices(hi.map(_ + off).toArray))
        Heap.of(a).map(h => CentredRoot(k, Box.fromExact(cube), h, Box.fromExact(cube.subBox(a))))
    }

  /** a_j <= x_j < a_j + 2^(k_j) on every axis. */
  def inRoot(box: Box, x: Vector[Dy]): Boolean =
    x.length == box.dim && box.corners.indices.forall { j =>
      compare(box.corners(j), x(j)) <= 0 && compare(x(j), add(box.corners(j), pow2(box.exponents(j)))) < 0
    }

  // Cell indices and labels -------------------------------------------------------------------------------------------

  /** Lem-CellIndex's definition on one axis, ExactLabeller's per-axis index: floor((x - a) 2^(p - k)) by Dyadic.sub
    * and floorScaled, for a <= x < a + 2^k. */
  def cellIndex(a: Dy, k: Int, p: Int, x: Dy): Either[NumRefusal, BigInt] =
    if (compare(x, a) < 0 || compare(x, add(a, pow2(k))) >= 0) Left(NotInRoot)
    else Right(Dyadic.floorScaled(Dyadic.sub(Dy.toExact(x), Dy.toExact(a)), p - k))

  /** Lem-CellIndex's display, (floor(x 2^(p - k)) - a 2^(p - k)) mod 2^p, p >= 1, no subtraction x - a (no Scala
    * before; L1mdeNumbers.cellIndexMod): refused unless p >= 1, x in [a, a + 2^k) and a 2^(p - k) an integer. */
  def cellIndexMod(a: Dy, k: Int, p: Int, x: Dy): Either[NumRefusal, BigInt] = {
    val s = p - k
    if (p < 1) Left(NeedOneBisection)
    else if (compare(x, a) < 0 || compare(x, add(a, pow2(k))) >= 0) Left(NotInRoot)
    else if (mulPow2(a, s).k < 0) Left(UnalignedCorner) // canonical: an integer has k >= 0
    else Right((floor(mulPow2(x, s)) - floor(mulPow2(a, s))).mod(BigInt(1) << p))
  }

  /** The heap code of x's depth-`depth` cell: ExactLabel's labeller (Lem-RootBoxR (iii)). Refused, as
    * L1mdeNumbers.labelAt, for a point of another arity and outside the box; then a coordinate that is no double. */
  def labelAt(box: Box, depth: Int, x: Vector[Dy]): Either[NumRefusal, BigInt] =
    if (x.length != box.dim) Left(AxesMismatch)
    else if (!inRoot(box, x)) Left(NotInRoot)
    else
      traverse(x)(toDouble).flatMap { xs =>
        box.exact.labeller(depth)(xs.toArray) match {
          case Some(v) => Right(v)
          case None => Left(NotInRoot)
        }
      }

  // Neighbour labels (Prop-NeighbourLabels) ---------------------------------------------------------------------------

  /** n_i(j): how many of the first j split axes (ExactRootBox.splitAxes) are i. */
  def axisCounts(box: Box, j: Int): Vector[Int] = {
    val axes = box.exact.splitAxes(j)
    Vector.tabulate(box.dim)(i => axes.count(_ == i))
  }

  /** (ii): c_i(u), the integer whose binary digits, most significant first, are u's turns on axis i in their order
    * (right is 1): the inverse of labelOfIndices (no Scala before). Turn t (1-based) is bit depth - t of u. */
  def labelCoords(box: Box, u: Heap): Vector[BigInt] = {
    val j = u.depth
    val axes = box.exact.splitAxes(j)
    Vector.tabulate(box.dim) { i =>
      axes.indices.filter(t => axes(t) == i).foldLeft(BigInt(0)) { (acc, t) =>
        acc * 2 + (if (u.v.testBit(j - 1 - t)) 1 else 0)
      }
    }
  }

  /** (ii), the inverse: the node of depth j with grid coordinates cs, ExactLabeller.labelOfIndices at depth j (the
    * digits interleaved along the split axes). Refused unless cs has one coordinate per axis, each in [0, 2^(n_i(j))). */
  def coordsLabel(box: Box, j: Int, cs: Vector[BigInt]): Either[NumRefusal, BigInt] = {
    val ns = axisCounts(box, j)
    if (cs.length != ns.length) Left(AxesMismatch)
    else
      cs.indices.find(i => cs(i).signum < 0 || cs(i) >= (BigInt(1) << ns(i))) match {
        case Some(i) => Left(OffGrid(i, cs(i), ns(i)))
        case None => Right(box.exact.labeller(j).labelOfIndices(cs.toArray))
      }
  }

  /** (iii): the labels of c(u) + e, e in { -1, 0, 1 }^d minus 0, inside the grid; the first axis varying slowest, -1
    * before 0 before 1 (L1mdeNumbers.neighbourLabels' order). */
  def neighbourLabels(box: Box, u: Heap): Vector[BigInt] = {
    val j = u.depth
    val c = labelCoords(box, u)
    val lb = box.exact.labeller(j)
    gridAround(c, axisCounts(box, j)).filter(_ != c).map(v => lb.labelOfIndices(v.toArray))
  }

  private def gridAround(c: Vector[BigInt], ns: Vector[Int]): Vector[Vector[BigInt]] =
    c.indices.foldRight(Vector(Vector.empty[BigInt])) { (i, rest) =>
      for {
        x <- Vector(c(i) - 1, c(i), c(i) + 1) if x.signum >= 0 && x < (BigInt(1) << ns(i))
        xs <- rest
      } yield x +: xs
    }
}
