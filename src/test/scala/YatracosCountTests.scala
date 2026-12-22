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

import org.apache.log4j.{ Logger, Level }
import org.apache.spark.rdd.RDD
import org.apache.spark.sql.SparkSession
import org.apache.spark.util.LongAccumulator

import org.scalatest.{ BeforeAndAfterAll, FlatSpec, Matchers }

import co.wiklund.disthist._
import co.wiklund.disthist.Types._
import co.wiklund.disthist.MDEFunctions._

/**
 * The Yatracos set counts of the validation data are computed per partition as values and
 * summed on the driver (sumCountMatrices), instead of being added to accumulators inside
 * mapPartitions. The two must agree on a single execution; only the value version stays
 * correct when the partitions are computed again.
 */
class YatracosCountTests extends FlatSpec with Matchers with BeforeAndAfterAll {

  override protected def beforeAll: Unit = {
    Logger.getLogger("org").setLevel(Level.ERROR)
    Logger.getLogger("akka").setLevel(Level.ERROR)
    SparkSession.builder.master("local").getOrCreate
  }

  private def getSpark: SparkSession = SparkSession.getActiveSession.get

  override protected def afterAll: Unit = {
    getSpark.stop
  }

  private val tn: Int => NodeLabel = NodeLabel(_)
  private val tree = WidestSplitTree(Rectangle(Vector(0.0), Vector(1.0)))

  /* Nested histograms, from fine to coarse (the example of MDETests) */
  private val hist1 = Histogram(tree, 100, LeafMap(Truncation(Vector(10, 11, 14, 30) map tn), Vector(23L, 24L, 21L, 32L)))
  private val hist2 = Histogram(tree, 100, LeafMap(Truncation(Vector(5, 14, 15) map tn), Vector(47L, 21L, 32L)))
  private val hist3 = Histogram(tree, 100, LeafMap(Truncation(Vector(2, 3) map tn), Vector(47L, 53L)))

  /* The CRP leaves in the layout mdeStep uses: index 0 is the finest density, k-1 the coarsest */
  private def crpLeavesOf(hists: Vector[Histogram]): (Array[(NodeLabel, Array[Double])], Depth) = {
    val crp = spacedHistToCRP(hists)
    val k = hists.length
    val leaves = crp.densities.truncation.leaves
    val crpLeaves = leaves.indices.map { i =>
      val values = new Array[Double](k)
      for (j <- 0 until k) {
        values(k - 1 - j) = crp.densities.vals(i).apply(s"$j")._1
      }
      (leaves(i), values)
    }.toArray
    (crpLeaves, leaves.map(_.depth).max)
  }

  /* 32 validation points, one in each cell at depth 5, in 4 partitions (each sorted left to right) */
  private def validationData: RDD[(NodeLabel, Count)] =
    getSpark.sparkContext.parallelize((32 until 64).map(l => (tn(l), 1L)), 4)

  private def accumulatorCounts(rdd: RDD[(NodeLabel, Count)], crpLeaves: Array[(NodeLabel, Array[Double])], maxDepth: Depth, k: Int, runs: Int)
    : (Array[Array[Count]], Array[(NodeLabel, Count)]) = {
    val sc = getSpark.sparkContext
    val accs = Array.ofDim[LongAccumulator](k, k)
    for (i <- 0 until k; j <- 0 until k if i != j) {
      accs(i)(j) = sc.longAccumulator(s"$i,$j")
    }
    val merged = rdd.mapPartitions(iter => yatracosSetsValidationCount(crpLeaves, iter, maxDepth, accs))
    var collected: Array[(NodeLabel, Count)] = null
    for (_ <- 0 until runs) {
      collected = merged.collect
    }
    val counts = Array.tabulate(k, k)((i, j) => if (i == j) 0L else accs(i)(j).value.longValue)
    (counts, collected)
  }

  private def valueCounts(rdd: RDD[(NodeLabel, Count)], crpLeaves: Array[(NodeLabel, Array[Double])], maxDepth: Depth, k: Int, runs: Int)
    : (Array[Array[Count]], Array[(NodeLabel, Count)]) = {
    val local = rdd.mapPartitions(iter => Iterator(yatracosSetsValidationCountMatrix(crpLeaves, iter, maxDepth, k)))
    var counts: Array[Array[Count]] = null
    for (_ <- 0 until runs) {
      counts = sumCountMatrices(local, k)
    }
    (counts, local.flatMap(_._1.toIterator).collect)
  }

  "sumCountMatrices" should "give the Yatracos set counts of the MDETests example" in {
    /* MDETests: with hist1 and hist2, 6 of the 32 points lie in each of the two Yatracos sets */
    val (crpLeaves, maxDepth) = crpLeavesOf(Vector(hist1, hist2))
    val (counts, _) = valueCounts(validationData, crpLeaves, maxDepth, 2, 1)
    counts(0)(1) shouldEqual 6L
    counts(1)(0) shouldEqual 6L
  }

  it should "equal the accumulator counts and merged leaves on a single execution" in {
    for (hists <- Vector(Vector(hist1, hist2), Vector(hist3, hist2, hist1))) {
      val k = hists.length
      val (crpLeaves, maxDepth) = crpLeavesOf(hists)
      val (accCounts, accMerged) = accumulatorCounts(validationData, crpLeaves, maxDepth, k, 1)
      val (valCounts, valMerged) = valueCounts(validationData, crpLeaves, maxDepth, k, 1)

      valCounts.map(_.toVector).toVector shouldEqual accCounts.map(_.toVector).toVector
      valMerged.toVector shouldEqual accMerged.toVector
      valCounts.map(_.sum).sum should be > 0L
    }
  }

  it should "not count a partition twice when it is computed again" in {
    val (crpLeaves, maxDepth) = crpLeavesOf(Vector(hist3, hist2, hist1))
    val k = 3
    val (once, _) = valueCounts(validationData, crpLeaves, maxDepth, k, 1)
    val (accTwice, _) = accumulatorCounts(validationData, crpLeaves, maxDepth, k, 2)
    val (valTwice, _) = valueCounts(validationData, crpLeaves, maxDepth, k, 2)

    valTwice.map(_.toVector).toVector shouldEqual once.map(_.toVector).toVector
    /* the accumulator version adds the recomputed partitions again */
    accTwice.map(_.toVector).toVector shouldEqual once.map(_.map(_ * 2).toVector).toVector
  }
}
