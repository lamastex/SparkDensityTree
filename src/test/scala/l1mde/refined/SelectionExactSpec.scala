/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 *'s Spec (the Scala standard
 * the L1MDE monograph, C6, C7b, C16). Overlaid at src/test/scala/l1mde/refined/SelectionExactSpec.scala.
 * Every check is against a reference that shares no code with Selection:
 *   Dbar'      against a 60-digit java.math.BigDecimal evaluation whose log is its own atanh series (JDK 11's BigDecimal
 *              has sqrt but no log), never Math or StrictMath: above Dbar always, and within 12 u of it;
 *   the test   splitsExact against a 100-digit BigDecimal evaluation of arc_J / 2 > max(xi low_J, eps0), and on exact ties
 *              built by hand (a tie never splits);
 *   the wiring every gap left in a settled search's U is settled by that independent evaluation, on random s* with and
 *              without a floor, on P and P_c.
 */
package l1mde.refined

import java.math.{ BigDecimal => JBD, MathContext }
import org.scalatest.FunSuite
import scala.util.Random

class SelectionExactSpec extends FunSuite {

  private val Seed = 20261208L
  private val MC = new MathContext(60)
  private val MC100 = new MathContext(100)
  private val One = JBD.ONE
  private val Two = new JBD(2)
  private val U = new JBD(java.lang.Math.ulp(1.0) / 2) // u = 2^-53, exactly

  /** ln y for y in [1, 2]: 2 atanh(z), z = (y - 1) / (y + 1) in [0, 1/3], the series z + z^3/3 + ... stopped at the
    * first K whose remainder bound 2 z^(2K+3) / ((2K + 3)(1 - z^2)) is below 10^-50. */
  private def lnNear1(y: JBD): JBD = {
    val z = y.subtract(One).divide(y.add(One), MC)
    val z2 = z.multiply(z, MC)
    val tol = new JBD("1e-50")
    @annotation.tailrec
    def go(k: Int, term: JBD, acc: JBD): JBD = {
      val acc1 = acc.add(term.divide(new JBD(2 * k + 1), MC), MC)
      val next = term.multiply(z2, MC) // z^(2k+3)
      val rem = Two.multiply(next, MC).divide(new JBD(2 * k + 3).multiply(One.subtract(z2, MC), MC), MC)
      if (rem.compareTo(tol) < 0) acc1 else go(k + 1, next, acc1)
    }
    Two.multiply(go(0, z, JBD.ZERO), MC)
  }
  private val Ln2 = lnNear1(Two)

  /** ln x for x > 0: x = 2^e y with y in [1, 2), ln x = e ln 2 + ln y (halving and doubling are exact in BigDecimal). */
  private def ln(x: JBD): JBD = {
    require(x.signum > 0, "ln of a non-positive number")
    @annotation.tailrec
    def norm(y: JBD, e: Int): (JBD, Int) =
      if (y.compareTo(Two) >= 0) norm(y.divide(Two), e + 1)
      else if (y.compareTo(One) < 0) norm(y.multiply(Two), e - 1)
      else (y, e)
    val (y, e) = norm(x, 0)
    lnNear1(y).add(Ln2.multiply(new JBD(e), MC), MC)
  }

  /** Dbar = sqrt(ln(2 |P|^2 / delta) / (2 phin)) to 60 digits, delta = 1 / k. */
  private def dbarRef(s: Int, phin: Long, k: Long): JBD =
    ln(new JBD((BigInt(s) * s * 2 * k).bigInteger)).divide(new JBD(2 * phin), MC).sqrt(MC)

  test("the reference log: ln 2 and ln 10 against their known digits") {
    assert(Ln2.subtract(new JBD("0.693147180559945309417232121458176568075500134360255254120680")).abs
      .compareTo(new JBD("1e-45")) < 0)
    assert(ln(new JBD(10)).subtract(new JBD("2.3025850929940456840179914546843642076011")).abs
      .compareTo(new JBD("1e-39")) < 0)
  }

  test("Dbar' is an outward dyadic upper bound of Dbar, within 12 u of it, on a grid and on random arguments") {
    val states = Seq(1, 2, 3, 7, 100, 1000, 12345, 1 << 20, Int.MaxValue)
    val phins = Seq(1L, 2L, 7L, 1000L, 999999L, 1L << 40, (1L << 52) - 1)
    val invs = Seq(20L, 21L, 1000L, 1000000000000L, 1L << 40)
    val r = new Random(Seed)
    val rnd = Seq.fill(2000)((1 + r.nextInt(Int.MaxValue), 1L + (r.nextLong() >>> 13), 20L + (r.nextLong() >>> 24)))
    for ((s, p, k) <- (for (s <- states; p <- phins; k <- invs) yield (s, p, k)) ++ rnd) {
      val got = new JBD(Selection.dbarFor(s, p, k)) // the double's exact value
      val ref = dbarRef(s, p, k)
      assert(got.compareTo(ref) >= 0, s"Dbar' below Dbar at |P| = $s, phin = $p, 1/delta = $k")
      assert(got.subtract(ref).compareTo(ref.multiply(U).multiply(new JBD(12))) <= 0,
        s"Dbar' more than 12 u above Dbar at |P| = $s, phin = $p, 1/delta = $k")
    }
  }

  test("Dbar refuses |P| < 1, phin outside [1, 2^52) and delta above 1/20") {
    intercept[IllegalArgumentException](Selection.dbarFor(0, 10L))
    intercept[IllegalArgumentException](Selection.dbarFor(1, 0L))
    intercept[IllegalArgumentException](Selection.dbarFor(1, 1L << 52))
    intercept[IllegalArgumentException](Selection.dbarFor(1, 10L, 19L))
  }

  /** arc_J / 2 > max(xi low_J, eps0) at 100 digits, low_J = dSum - 2 dbar - halfArc; None when the two sides are within
    * 1e-80 of the operands' scale max(1, |dSum|, |halfArc|) (too close for the reference to decide). The band is
    * RELATIVE because the reference's error is ( on: halfArc reaches 2^103 and dSum 2^82,
    * past an absolute 1e-80). With s = max(1, |dSum|, |halfArc|) and dbar <= 1, xi <= 2, eps0 <= 1 in every caller:
    *   dSum, halfArc  rounded to 100 digits by frac: each within 5e-100 s;
    *   2 dbar         exact (no MathContext);
    *   low            two subtractions, results at most 3 s and 4 s: low within (5 + 5 + 15 + 20)e-100 s = 4.5e-99 s;
    *   xl = xi low    xi <= 2 doubles low's error, the product (at most 8 s) rounds once: within 1.3e-98 s; m likewise;
    *   diff           halfArc's error, m's, one rounding of a result at most 9 s: within 1.8e-98 s < 1e-97 s,
    * which the band 1e-80 s covers 17 orders over. */
  private def refSplits(dSum: JBD, halfArc: JBD, dbar: Double, xi: Double, eps0: Double): Option[Boolean] = {
    val low = dSum.subtract(new JBD(dbar).multiply(Two), MC100).subtract(halfArc, MC100)
    val xl = new JBD(xi).multiply(low, MC100)
    val e = new JBD(eps0)
    val m = if (xl.compareTo(e) > 0) xl else e
    val diff = halfArc.subtract(m, MC100)
    val scale = Seq(One, dSum.abs, halfArc.abs).reduceLeft((a, b) => if (a.compareTo(b) >= 0) a else b)
    if (diff.abs.compareTo(new JBD("1e-80").multiply(scale)) < 0) None else Some(diff.signum > 0)
  }

  private def splits(dNum: BigInt, denom: BigInt, span: BigInt, arcNum: BigInt, arcDen: BigInt, dbar: Double, xi: Double,
                     eps0: Double): Boolean =
    Selection.splitsExact(dNum, denom, span, arcNum, arcDen, Selection.exactOf(dbar), Selection.exactOf(xi),
      Selection.exactOf(eps0))

  private def frac(n: BigInt, d: BigInt): JBD = new JBD(n.bigInteger).divide(new JBD(d.bigInteger), MC100)

  test("splitsExact equals a 100-digit evaluation of the settling inequality on random inputs") {
    val r = new Random(Seed + 1)
    var undecided = 0
    for (_ <- 1 to 20000) {
      val denom = BigInt(80, r) + 1
      val dNum = BigInt(82, r)
      val arcDen = BigInt(60, r) + 1
      val arcNum = (BigInt(60, r) mod arcDen) + 1
      val span = BigInt(1 + r.nextInt(44), r)
      val dbar = r.nextDouble() * math.pow(2.0, -r.nextInt(20))
      val xi = if (r.nextBoolean()) 0.1 else r.nextDouble() * 2
      val eps0 = if (r.nextBoolean()) 0.001 else r.nextDouble() * math.pow(2.0, -r.nextInt(30))
      val halfArc = frac(span * arcNum, arcDen * 2)
      refSplits(frac(dNum, denom), halfArc, dbar, xi, eps0) match {
        case Some(want) => assert(splits(dNum, denom, span, arcNum, arcDen, dbar, xi, eps0) == want,
          s"dNum/denom = $dNum/$denom, arc = $span * $arcNum / $arcDen, dbar = $dbar, xi = $xi, eps0 = $eps0")
        case None => undecided += 1
      }
    }
    assert(undecided == 0, s"$undecided random cases within the reference's band of a tie")
  }

  test("an exact tie never splits; one ulp to the other side does") {
    val (one, two, three) = (BigInt(1), BigInt(2), BigInt(3))
    // arc_J / 2 = 1/2 against eps0 = 1/2 (xi = 0): a tie
    assert(!splits(one, one, one, one, one, 0.0, 0.0, 0.5))
    assert(splits(one, one, one, one, one, 0.0, 0.0, java.lang.Math.nextDown(0.5)))
    // arc_J / 2 = 1/2 against xi low_J, xi = 1, low_J = 3/2 - 2 dbar - 1/2: a tie at dbar = 1/4
    assert(!splits(three, two, one, one, one, 0.25, 1.0, 0.0))
    assert(splits(three, two, one, one, one, java.lang.Math.nextUp(0.25), 1.0, 0.0))
    assert(!splits(three, two, one, one, one, java.lang.Math.nextDown(0.25), 1.0, 0.0))
    // thirds and sixths, which no double holds: Delta sum 1/3, arc_J / 2 = 1/6, dbar 0, xi 1, eps0 0: low_J = 1/6, a tie
    assert(!splits(one, three, one, one, three, 0.0, 1.0, 0.0))
  }

  /** A random s* on [0, 1) at depth d by the walk W(0), with validation counts per completion leaf of s*. */
  private def randomCase(r: Random, d: Int): (Vector[(BigInt, Long)], Map[BigInt, Long], Long, Long) = {
    def label(x: Double): BigInt = (BigInt(1) << d) + BigInt(math.floor(x * (1 << d)).toLong)
    def draw(): Double = { val u = r.nextDouble(); if (r.nextBoolean()) u * u else u }
    val nTr = 200 + r.nextInt(2000)
    val nVa = 50 + r.nextInt(800)
    val atoms = Vector.fill(nTr)(label(draw())).groupBy(identity).map { case (v, a) => (v, a.length.toLong) }.toVector.sortBy(_._1)
    val stored = MergeWalk.walk(atoms.iterator, math.ceil(math.sqrt(nTr.toDouble)).toLong, 0).outputs.toVector
    val loc = new Selection.LabelLocator(stored.map(_._1))
    val kappa = Vector.fill(nVa)(loc.locate(label(draw()))).groupBy(identity).map { case (v, a) => (v, a.length.toLong) }
    (stored, kappa, nTr.toLong, nVa.toLong)
  }

  test("the wiring: every gap left in a settled exact search's U is settled by the independent evaluation") {
    val r = new Random(Seed + 2)
    for (_ <- 1 to 300) {
      val d = 6 + r.nextInt(5)
      val (stored, kappa, nPrime, phin) = randomCase(r, d)
      val rule = if (r.nextBoolean()) Backtrack.LeastCount else Backtrack.LeastDifference
      val atomic = r.nextBoolean()
      val floor = if (r.nextBoolean()) Selection.Floor.Zero else Selection.Floor.pow2(1 + r.nextInt(4))
      val k = 2 + r.nextInt(8)
      val states = Backtrack.steps(stored, rule, atomic).steps.length + 1
      val dbar = if (r.nextBoolean()) Selection.dbarFor(states, phin) else r.nextDouble() * 0.05
      val (xi, eps0) = (if (r.nextBoolean()) 0.1 else r.nextDouble(), if (r.nextBoolean()) 0.001 else r.nextDouble() * 0.01)
      val res = Selection.search(stored, kappa, nPrime, phin, d, rule, k, xi, eps0, dbar, atomic, fast = false, floor = floor)
      assert(res.settled, "the search ends with every gap settled")
      val num = res.scored.map(s => s.state -> s.exactNum).toMap
      val q = BigInt(1) << floor.exp
      val arcDen = BigInt(nPrime) * (BigInt(1) << res.path.scaleExp) * q
      val arcs = res.path.arcs
      for (Seq(a, b) <- res.u.sliding(2) if b - a >= 2) {
        val halfArc = frac((arcs(b) - arcs(a)) * (q - floor.p), arcDen * 2)
        refSplits(frac(num(a) + num(b), res.denom), halfArc, dbar, xi, eps0) match {
          case Some(want) => assert(!want, s"gap ($a, $b) of U left unsettled by the reference")
          case None => // a tie within the reference's band: the exact test keeps it settled, which the tie law above checks
        }
      }
    }
  }
}
