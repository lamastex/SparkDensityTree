/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The L1 evaluator of the harness . Overlaid at
 * src/test/scala/l1mde/refined/L1EvaluatorSpec.scala; run with ias.spark submit --build-only --sbt
 * "testOnly l1mde.refined.L1EvaluatorSpec". The cells and the point location against brute force; the exact error
 * against the uniform on worked cases; the Monte Carlo error against the exact value (leaves outside the truth's support
 * included) and against quadrature; the bounded Scheffe term against the plain |1 - rho| under a Cauchy truth; and the
 * exploding heavy-tailed truth with leaves past depth 62.
 */
package l1mde.refined

import org.scalatest.FunSuite

class L1EvaluatorSpec extends FunSuite {

  /** A random paving of the root: split `splits` random leaves, none below maxDepth. */
  private def randomPaving(r: Rng, splits: Int, maxDepth: Int): Vector[BigInt] = {
    var leaves = Vector(BigInt(1))
    for (_ <- 1 to splits) {
      val i = r.nextInt(leaves.length)
      val l = leaves(i)
      if (l.bitLength - 1 < maxDepth) leaves = leaves.patch(i, Seq(l << 1, (l << 1) + 1), 1)
    }
    leaves
  }

  private def simpson(g: Double => Double, a: Double, b: Double, n: Int): Double = {
    val h = (b - a) / n
    var s = g(a) + g(b)
    var i = 1
    while (i < n) { s += (if (i % 2 == 1) 4 else 2) * g(a + i * h); i += 1 }
    s * h / 3
  }

  private val hulls: Seq[(Array[Double], Array[Double])] = Seq(
    (Array(0.0), Array(0.75)),
    (Array(-3.0, 0.1), Array(2.5, 0.3)),
    (Array(-1e6, 5.0, -0.125), Array(3.7, 5.0, 0.0)), // a constant axis
    (Array(1e-3, -7.25), Array(2.0e3, 1e-2)))

  test("cells have the volume of their depth, and each cell's lower corner labels back to the cell") {
    val r = new Rng(11)
    for ((mins, maxs) <- hulls) {
      val root = ExactRootBox.fromHull(mins, maxs)
      randomPaving(r, 300, 40).foreach { lab =>
        val b = Cells.bounds(root, lab)
        val depth = lab.bitLength - 1
        val vol = java.lang.Math.scalb(1.0, root.sideExp.sum - depth)
        assert(math.abs(Cells.volume(b) / vol - 1) < 1e-12)
        assert(root.label(b.map(_._1), depth) == Some(lab))
      }
    }
  }

  test("heightAt finds the one leaf that holds a point, as a brute-force scan of the cells does") {
    val r = new Rng(12)
    for ((mins, maxs) <- hulls) {
      val root = ExactRootBox.fromHull(mins, maxs)
      val kept = randomPaving(r, 200, 30).filter(_ => r.uniform() < 0.7)
      val fn = new LeafHistogram(root, kept.map(l => l -> (1 + r.uniform())).toMap)
      assert(fn.isAntichain)
      val boxes = kept.map(l => l -> Cells.bounds(root, l))
      for (_ <- 1 to 2000) {
        val x = Array.tabulate(root.dim) { j =>
          val lo = java.lang.Math.scalb(root.q(j).toDouble, root.cornerExp(j))
          val w = java.lang.Math.scalb(1.0, root.sideExp(j))
          lo - w / 4 + 1.5 * w * r.uniform()
        }
        val brute = boxes.find { case (_, b) => b.indices.forall(j => x(j) >= b(j)._1 && x(j) < b(j)._2) }
          .map(p => fn.heights(p._1)).getOrElse(0.0)
        assert(fn.heightAt(x) == brute, s"at ${x.mkString("(", ", ", ")")}")
      }
    }
  }

  test("fromCounts: the height is count / (n vol(cell)) and the mass is the counted fraction") {
    val root = ExactRootBox.fromHull(Array(-3.0, 0.1), Array(2.5, 0.3))
    val fn = LeafHistogram.fromCounts(root, Map(BigInt(2) -> 3L, BigInt(6) -> 1L, BigInt(7) -> 4L), 10)
    val vol = java.lang.Math.scalb(1.0, root.sideExp.sum)
    assert(math.abs(fn.heights(BigInt(2)) / (0.3 / (vol / 2)) - 1) < 1e-15)
    assert(math.abs(fn.heights(BigInt(7)) / (0.4 / (vol / 4)) - 1) < 1e-15)
    assert(math.abs(fn.mass - 0.8) < 1e-12 && fn.isAntichain)
  }

  test("the exact L1 error against the uniform: worked cases") {
    val unit1 = Crosses.uniformCube(1)
    val r01 = ExactRootBox.fromHull(Array(0.0), Array(0.75))
    val r02 = ExactRootBox.fromHull(Array(0.0), Array(1.5))
    assert(Cells.bounds(r01, BigInt(1)).head == ((0.0, 1.0)) && Cells.bounds(r02, BigInt(1)).head == ((0.0, 2.0)))
    def l1(root: ExactRootBox, hs: (Int, Double)*): Double =
      L1Evaluator.exactAgainstUniform(unit1, new LeafHistogram(root, hs.map { case (l, h) => BigInt(l) -> h }.toMap)).value
    assert(l1(r01, 1 -> 1.0) == 0.0)
    assert(math.abs(l1(r01, 2 -> 1.5, 3 -> 0.5) - 0.5) < 1e-15)
    assert(math.abs(l1(r01, 2 -> 2.0) - 1.0) < 1e-15, "a missing leaf pays the truth's mass there")
    assert(math.abs(l1(r02, 2 -> 0.5, 3 -> 0.5) - 1.0) < 1e-15, "a leaf outside the support pays its own mass")
  }

  test("Monte Carlo against the exact value for the uniform truth, with leaves outside its support") {
    val u = Crosses.uniformCube(2)
    val root = ExactRootBox.fromHull(Array(0.0, 0.0), Array(1.4, 0.9)) // [0, 2) x [0, 1)
    val r = new Rng(13)
    val raw = randomPaving(r, 300, 14).map(l => l -> r.uniform()).toMap
    val m = new LeafHistogram(root, raw).mass
    val fn = new LeafHistogram(root, raw.map { case (l, h) => l -> h / m })
    val exact = L1Evaluator.exactAgainstUniform(u, fn).value
    val mc = L1Evaluator.monteCarlo(u, fn, 400000, new Rng(14))
    assert(mc.stdErr > 0 && mc.stdErr < 0.01)
    assert(math.abs(mc.value - exact) < 5 * mc.stdErr, s"Monte Carlo ${mc.value} +- ${mc.stdErr}, exact $exact")
  }

  test("Monte Carlo against quadrature for a truth positive everywhere (the Gaussian, d = 1)") {
    val f = new Elliptical(GaussianKernel, Array(0.0), Linalg.scaledIdentity(1, 1.0))
    val root = ExactRootBox.fromHull(Array(-3.0), Array(3.0)) // [-8, 8)
    val leaves = (64 until 128).map(BigInt(_)) // depth 6: 64 cells of width 1/4
    val fn = new LeafHistogram(root, leaves.map { l =>
      val (lo, hi) = Cells.bounds(root, l).head
      l -> math.exp(f.logDensity(Array((lo + hi) / 2)))
    }.toMap)
    val quad = leaves.map { l =>
      val (lo, hi) = Cells.bounds(root, l).head
      val h = fn.heights(l)
      simpson(x => math.abs(math.exp(f.logDensity(Array(x))) - h), lo, hi, 400)
    }.sum
    val mc = L1Evaluator.monteCarlo(f, fn, 400000, new Rng(15))
    assert(math.abs(mc.value - quad) < 5 * mc.stdErr + 1e-6, s"Monte Carlo ${mc.value} +- ${mc.stdErr}, quadrature $quad")
  }

  test("a Cauchy truth with a histogram far from it: the bounded Scheffe term against the plain |1 - rho|") {
    val f = new Elliptical(StudentTKernel(1.0), Array(0.0), Linalg.scaledIdentity(1, 1.0))
    val root = ExactRootBox.fromHull(Array(-3.0), Array(3.0)) // [-8, 8)
    val far = BigInt(15) // depth 3: [6, 8)
    assert(Cells.bounds(root, far).head == ((6.0, 8.0)))
    val fn = new LeafHistogram(root, Map(far -> 0.5)) // mass 1, above f on all of [6, 8)
    val exact = 2 - 2 * (math.atan(8) - math.atan(6)) / math.Pi
    val draws = 200000
    val mc = L1Evaluator.monteCarlo(f, fn, draws, new Rng(18))
    // the plain form on the same draws: the average of |1 - rho|, unbiased here, but rho reaches 0.5 / f(8) ~ 100
    val r = new Rng(18)
    val ts = Array.fill(draws) {
      val y = f.draw(r)
      val h = fn.heightAt(y)
      math.abs(1 - (if (h == 0.0) 0.0 else math.exp(math.log(h) - f.logDensity(y))))
    }
    val plain = ts.sum / draws
    val plainErr = math.sqrt(ts.map(t => (t - plain) * (t - plain)).sum / (draws - 1) / draws)
    assert(math.abs(mc.value - exact) < 5 * mc.stdErr, s"Monte Carlo ${mc.value} +- ${mc.stdErr}, exact $exact")
    assert(mc.stdErr < 0.002 && plainErr > 10 * mc.stdErr, s"bounded +- ${mc.stdErr}, plain +- $plainErr")
  }

  test("the exploding heavy-tailed truth: a count table past depth 62 is a histogram of mass 1 with a finite error") {
    val f = Crosses.radial(2, 1.5, 1.0)
    val r = new Rng(16)
    val n = 20000
    val xs = Array.fill(n)(f.draw(r))
    val root = ExactRootBox.fromHull(Array.tabulate(2)(j => xs.map(_(j)).min), Array.tabulate(2)(j => xs.map(_(j)).max))
    val depth = math.max(root.unitDepth + 6, 64)
    val counts = xs.groupBy(x => root.label(x, depth).get).map { case (l, v) => l -> v.length.toLong }
    val fn = LeafHistogram.fromCounts(root, counts, n)
    assert(fn.maxDepth > 62 && fn.isAntichain && math.abs(fn.mass - 1) < 1e-12)
    xs.take(100).foreach(x => assert(fn.heightAt(x) > 0))
    val mc = L1Evaluator.monteCarlo(f, fn, 100000, new Rng(17))
    assert(mc.value >= 0 && mc.value <= 2 && mc.stdErr > 0 && !mc.stdErr.isNaN, s"$mc")
  }
}
