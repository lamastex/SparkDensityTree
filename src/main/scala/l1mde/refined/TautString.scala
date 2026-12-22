/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * T1a of the L1MDE monograph, Sec. 3 (a) (the code lives under
 * ): the taut string inside the Kolmogorov tube, a builder of T_fit for AxisMap.fromFit.
 * - The string (Davies and Kovac 2004, sec. 3.2; archived at ): the shortest
 *   curve from (x_(1), 0) to (x_(n), 1) within eps of the empirical distribution function E_n. It is piecewise linear,
 *   non-decreasing, with knots where it touches the tube's boundaries, and its slope has the fewest modes in the tube.
 * - The gates: E_n jumps at each distinct value v from N_<(v) / n to N_<=(v) / n, so a continuous curve within eps of E_n
 *   passes v at a height in [N_<=(v) / n - eps, N_<(v) / n + eps], cut to [0, 1]; a non-decreasing curve through every
 *   gate stays within eps of E_n between them. A tie group of more than 2 eps n points empties its gate, and one at an
 *   end of more than eps n points puts that end (0 at x_(1), 1 at x_(n)) outside the tube: both refused (TieRefused), and
 *   mapOrLevels then falls back to the levels builder on that axis alone (review DR2).
 * - The tube is exact (sec. 3): eps is the DKW eps for delta = n^-2 (as AxisMap.level), sqrt(log(2 n^2) / (2 n)),
 *   rounded UP to a multiple of 2^-EpsBits, so every gate end is an integer over n 2^EpsBits.
 * - The funnel: an apex and two chains from it, to the last upper gate end (convex: held down by upper ends) and to the
 *   last lower one (concave: held up by lower ends). A new end goes on its own chain after popping the ends it makes
 *   redundant; when that chain is down to the apex and the new segment crosses the other chain, the apex walks along the
 *   other chain, each step a knot. Every end is pushed once and popped at most once, so O(n) steps, and every turn is the
 *   sign of a cross product of Dyadic abscissae and integer ordinates: exact.
 * TautStringSpec checks the string against the exact minimiser of sum (dy)^2 / dx over the polylines through the gate ends.
 */
package l1mde.refined

import scala.collection.mutable.ArrayBuffer

object TautString {
  /** The tube's half-width is epsUnits / 2^EpsBits. */
  val EpsBits: Int = 32

  /** The DKW eps for delta = n^-2, sqrt(log(2 n^2) / (2 n)), as an integer over 2^EpsBits: the floating-point value scaled,
    * floored, plus one, so the rounding never narrows the tube. */
  def epsUnits(n: Long): BigInt = {
    require(n >= 1, "TautString: n at least 1")
    val eps = math.sqrt(math.log(2.0 * n * n) / (2.0 * n))
    BigInt(math.floor(java.lang.Math.scalb(eps, EpsBits)).toLong) + 1
  }

  /** The gates of a sorted sample: its distinct values xs and each one's lower and upper end over the denominator
    * den = n 2^EpsBits; with two or more values the first gate is the point 0 and the last the point den. */
  final case class Gates(xs: Array[Double], lo: Array[BigInt], hi: Array[BigInt], den: BigInt)

  /** The tube's refusal of a group of equal values: more than 2 eps n inside, more than eps n at an end. An
    * IllegalArgumentException, so a caller refusing any bad input still catches it; mapOrLevels falls back on it alone. */
  final class TieRefused(msg: String) extends IllegalArgumentException(msg)

  /** The gates of the sorted sample in the tube of half-width epsU / 2^EpsBits. */
  def gates(sorted: Array[Double], epsU: BigInt): Gates = {
    require(sorted.nonEmpty, "TautString: an empty sample")
    require(epsU.signum > 0, "TautString: eps > 0")
    val vs = ArrayBuffer.empty[Double]
    val cum = ArrayBuffer.empty[Long] // N_<=(v) of each distinct value v
    var i = 0
    while (i < sorted.length) {
      val x = sorted(i)
      require(!x.isNaN && !x.isInfinite, s"TautString: $x is not finite")
      require(vs.isEmpty || vs.last <= x, "TautString: the sample is not sorted")
      if (vs.nonEmpty && vs.last == x) cum(cum.length - 1) = i + 1L else { vs += x; cum += i + 1L }
      i += 1
    }
    val n = sorted.length.toLong
    val den = BigInt(n) << EpsBits
    val k = vs.length
    if (k == 1) return Gates(vs.toArray, Array(BigInt(0)), Array(BigInt(0)), den) // a degenerate axis: no string
    val e = epsU * n
    def below(j: Int): Long = if (j == 0) 0L else cum(j - 1)
    val lo = Array.tabulate(k)(j => ((BigInt(cum(j)) << EpsBits) - e).max(BigInt(0)))
    val hi = Array.tabulate(k)(j => ((BigInt(below(j)) << EpsBits) + e).min(den))
    // the ends first: their limit eps n is the stricter, so an end group gets the end's message
    if (lo(0).signum != 0 || hi(k - 1) != den)
      throw new TieRefused(s"TautString: the ${cum(0)} points at x_(1) or the ${n - below(k - 1)} at x_(n) exceed the " +
        "tube's eps n at an end, so 0 at x_(1) or 1 at x_(n) lies outside it")
    for (j <- 0 until k)
      if (lo(j) > hi(j)) throw new TieRefused(s"TautString: ${cum(j) - below(j)} points at ${vs(j)} exceed the tube's 2 eps n")
    hi(0) = BigInt(0)
    lo(k - 1) = den
    Gates(vs.toArray, lo, hi, den)
  }

  /** A chain of gate ends (index, ordinate) from the apex, as a deque: popped at either end, restarted at a new apex. */
  private final class Chain(i0: Int, y0: BigInt) {
    private val is = ArrayBuffer(i0)
    private val ys = ArrayBuffer(y0)
    private var h = 0
    def size: Int = is.length - h
    /** t >= 0 from the apex, t < 0 from the far end (-1 the last). */
    def i(t: Int): Int = if (t >= 0) is(h + t) else is(is.length + t)
    def y(t: Int): BigInt = if (t >= 0) ys(h + t) else ys(ys.length + t)
    def push(a: Int, b: BigInt): Unit = { is += a; ys += b }
    def popLast(): Unit = { is.remove(is.length - 1); ys.remove(ys.length - 1) }
    def popFirst(): Unit = h += 1
    def restart(a: Int, b: BigInt): Unit = { is.clear(); ys.clear(); h = 0; push(a, b) }
  }

  /** The taut string through the gates: its knots as gate indices and ordinates over g.den, from (0, 0) to
    * (k - 1, den); one knot (0, 0) for a degenerate axis. */
  def string(g: Gates): (Array[Int], Array[BigInt]) = {
    val k = g.xs.length
    if (k == 1) return (Array(0), Array(BigInt(0)))
    val xd = g.xs.map(Dyadic.of)
    // the sign of slope(o, a) - slope(o, b), for x_a, x_b > x_o: (y_a - y_o)(x_b - x_o) - (y_b - y_o)(x_a - x_o)
    def cmp(o: Int, oy: BigInt, a: Int, ay: BigInt, b: Int, by: BigInt): Int = {
      val dxa = Dyadic.sub(xd(a), xd(o))
      val dxb = Dyadic.sub(xd(b), xd(o))
      Dyadic.compare(Dyadic((ay - oy) * dxb.c, dxb.e), Dyadic((by - oy) * dxa.c, dxa.e))
    }
    val up = new Chain(0, BigInt(0)) // to the last upper end: convex
    val dn = new Chain(0, BigInt(0)) // to the last lower end: concave
    val ki = ArrayBuffer(0)
    val ky = ArrayBuffer(BigInt(0))
    var ai = 0
    var ay = BigInt(0)
    // the apex walks to c's next end (a knot); the other chain restarts there
    def advance(c: Chain, other: Chain): Unit = {
      ai = c.i(1); ay = c.y(1)
      ki += ai; ky += ay
      c.popFirst()
      other.restart(ai, ay)
    }
    for (j <- 1 until k) {
      val hj = g.hi(j)
      // an upper end on or above the segment from its predecessor to (j, hj) no longer holds the string down
      while (up.size >= 2 && cmp(up.i(-2), up.y(-2), up.i(-1), up.y(-1), j, hj) >= 0) up.popLast()
      // down to the apex: the segment to (j, hj) must pass above the lower chain's first end
      if (up.size == 1) while (dn.size >= 2 && cmp(ai, ay, j, hj, dn.i(1), dn.y(1)) < 0) advance(dn, up)
      up.push(j, hj)
      val lj = g.lo(j)
      while (dn.size >= 2 && cmp(dn.i(-2), dn.y(-2), dn.i(-1), dn.y(-1), j, lj) <= 0) dn.popLast()
      if (dn.size == 1) while (up.size >= 2 && cmp(ai, ay, j, lj, up.i(1), up.y(1)) > 0) advance(up, dn)
      dn.push(j, lj)
    }
    // the last gate is the point den, the end of both chains, which then run straight from the apex to it
    ki += k - 1
    ky += g.den
    (ki.toArray, ky.toArray)
  }

  /** The knots of the taut string of the sorted sample in the tube of half-width epsU / 2^EpsBits: abscissae (values
    * of the sample) and ordinates in [0, 1], the first 0 and the last 1. */
  def knots(sorted: Array[Double], epsU: BigInt): (Array[Double], Array[Rational]) = {
    val g = gates(sorted, epsU)
    val (ki, ky) = string(g)
    (ki.map(i => g.xs(i)), ky.map(y => Rational.of(y, g.den)))
  }

  /** T1a's map of one axis from its sorted sample, (1 - eta) times the taut string in the DKW tube plus eta T0
    * (AxisMap.fromFit), and the string's number of knots. */
  def map(sorted: Array[Double], eta: Rational = AxisMap.DefaultEta): (AxisMap, Int) = {
    val (kx, ky) = knots(sorted, epsUnits(sorted.length.toLong))
    (AxisMap.fromFit(kx, ky, eta), kx.length)
  }

  /** map with the per-axis fallback (DR2), so one atom on one axis never aborts a run: when the tube refuses a
    * tie group (TieRefused), the levels builder on this axis, AxisMap.levels(n, cap) at the order statistics of rank
    * AxisMap.rankAt, the map EBSelect's t1=levels builds by a distributed sort. Returns the map, its fit knots and the
    * builder used: "taut", "levels", or "T0" on a degenerate axis (one distinct value: T0 alone, eta = 1). */
  def mapOrLevels(sorted: Array[Double], cap: Long, eta: Rational = AxisMap.DefaultEta): (AxisMap, Int, String) =
    try {
      val (m, kn) = map(sorted, eta)
      (m, kn, if (kn == 1) "T0" else "taut")
    } catch {
      case _: TieRefused =>
        val n = sorted.length.toLong
        val lv = AxisMap.levels(n, cap)
        (AxisMap.fromLevels(lv.map(p => sorted((AxisMap.rankAt(p, n) - 1).toInt)), lv, eta), lv.length, "levels")
    }
}
