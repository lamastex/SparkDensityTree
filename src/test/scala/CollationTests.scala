/**************************************************************************
 * Copyright 2026 Raazesh Sainudiin
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 * http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 **************************************************************************/

import scala.math.abs

import org.scalatest.{ FlatSpec, Matchers }

import co.wiklund.disthist._
import co.wiklund.disthist.Types._
import co.wiklund.disthist.LeafMapFunctions._
import co.wiklund.disthist.SpatialTreeFunctions._
import co.wiklund.disthist.HistogramFunctions._
import co.wiklund.disthist.MDEFunctions._

/**
 * Nested collation when the operand that looks finer (more leaves) is in fact the coarser one.
 *
 * Three nested histograms on the unit square, each with a single nonempty leaf:
 *   key "0": the root (label 1),
 *   key "1": rho-L (label 2),
 *   key "2": rho-LL (label 4).
 * Collated coarsest-first, as MDEFunctions.mdeStep does, the common refinement has the
 * leaves 4, 5, 3 (in left-to-right order). In the second collation the running collation
 * has two leaves (2, 3) and the new histogram one leaf (4), so mrpOperate first guesses
 * the wrong operand as the finer one and must swap the two.
 */
class CollationTests extends FlatSpec with Matchers {

  private val tn: Int => NodeLabel = NodeLabel(_)
  private val tree = widestSideTreeRootedAt(Rectangle(Vector(0.0, 0.0), Vector(1.0, 1.0)))

  private def singleLeafHistogram(lab: Int): Histogram =
    Histogram(tree, 4L, LeafMap(Truncation(Vector(tn(lab))), Vector(4L)))

  private val tol = 1e-12

  "mrpOperate (nested)" should "swap the operands when the one with more leaves is the coarser one" in {
    val coarser = LeafMap(Truncation(Vector(2, 3) map tn), Vector(10, 20))
    val finer = LeafMap(Truncation(Vector(4) map tn), Vector(1))
    val op = (x: Int, y: Int) => x + y

    val result = mrpOperate(coarser, finer, op, 0, true)
    result.leaves shouldEqual (Vector(4, 5, 3) map tn)
    result.vals shouldEqual Vector(11, 10, 20)

    val swapped = mrpOperate(finer, coarser, op, 0, true)
    swapped.leaves shouldEqual (Vector(4, 5, 3) map tn)
    swapped.vals shouldEqual Vector(11, 10, 20)
  }

  "spacedHistToCRP" should "give the union leaves 4, 5, 3 for the root, rho-L and rho-LL histograms" in {
    val hists = Vector(1, 2, 4).map(singleLeafHistogram)
    val crp = spacedHistToCRP(hists)

    crp.keySet shouldEqual Set("0", "1", "2")
    crp.densities.leaves shouldEqual (Vector(4, 5, 3) map tn)
  }

  it should "carry each key's density to the cells it covers" in {
    val hists = Vector(1, 2, 4).map(singleLeafHistogram)
    val crp = spacedHistToCRP(hists)

    /* density of each single-leaf histogram on its leaf: count / (total * volume) */
    val expected: Map[String, Vector[Double]] = Map(
      "0" -> Vector(1.0, 1.0, 1.0), /* root covers 4, 5 and 3 */
      "1" -> Vector(2.0, 2.0, 0.0), /* rho-L covers 4 and 5 */
      "2" -> Vector(4.0, 0.0, 0.0)  /* rho-LL is 4 */
    )
    val expectedVols = Vector(0.25, 0.25, 0.5)

    for (key <- Vector("0", "1", "2")) {
      val dens = crp.densities.vals.map(m => m(key)._1)
      val vols = crp.densities.vals.map(m => m(key)._2)
      for (i <- 0 until 3) {
        assert(abs(dens(i) - expected(key)(i)) < tol, s"key $key, leaf ${crp.densities.truncation.leaves(i)}")
        assert(abs(vols(i) - expectedVols(i)) < tol, s"key $key, leaf ${crp.densities.truncation.leaves(i)}")
      }
    }
  }

  it should "give the same result through collateNested called one histogram at a time" in {
    val Vector(h0, h1, h2) = Vector(1, 2, 4).map(singleLeafHistogram)
    val viaCollate = toCollatedHistogram(h0, "0").collateNested(h1, "1").collateNested(h2, "2")
    val viaCRP = spacedHistToCRP(Vector(h0, h1, h2))

    viaCollate.densities.leaves shouldEqual viaCRP.densities.leaves
    viaCollate.densities.vals shouldEqual viaCRP.densities.vals
  }
}
