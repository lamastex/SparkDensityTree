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
import org.apache.spark.sql.SparkSession
import org.apache.spark.util.LongAccumulator

import org.scalatest.{ BeforeAndAfterAll, FlatSpec, Matchers }

import co.wiklund.disthist._
import co.wiklund.disthist.Types._
import co.wiklund.disthist.MergeEstimatorFunctions._
import co.wiklund.disthist.SubtreePartitionerFunctions._

/**
 * A local (per-partition) merge sees only its own partition's data, so it must not
 * relabel a lone subtree as the root; only the driver, which sees all the data, may.
 * mergeLeavesRDD therefore always finishes the merge on the driver with depth limit 0.
 */
class LocalMergeTests extends FlatSpec with Matchers with BeforeAndAfterAll {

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

  private def leaves(labs: Int*): Vector[(NodeLabel, Count)] = labs.toVector.map(l => (tn(l), 1L))

  "maximalSubtreesDecreaseDepth" should "raise a lone subtree only up to the depth limit" in {
    maximalSubtreesDecreaseDepth(Array((tn(8), 2L)), 2).toVector shouldEqual Vector((tn(4), 2L))
    maximalSubtreesDecreaseDepth(Array((tn(8), 2L)), 3).toVector shouldEqual Vector((tn(8), 2L))
  }

  it should "still raise a lone subtree to the root when the depth limit is 0" in {
    maximalSubtreesDecreaseDepth(Array((tn(8), 2L))).toVector shouldEqual Vector((tn(1), 2L))
    maximalSubtreesDecreaseDepth(Array((tn(8), 2L)), 0).toVector shouldEqual Vector((tn(1), 2L))
  }

  "maximalCountSubtreeGeneration" should "not relabel a partition's single subtree as the root in a local walk" in {
    /* leaves 16 and 17 lie below node 4 (depth 2); depth limit 2 */
    val local = maximalCountSubtreeGeneration(leaves(16, 17).toIterator, new LongAccumulator, 3L, 2).toVector
    local shouldEqual Vector((tn(4), 2L))
  }

  "mergeLeavesRDD" should "give the root alone for one partition whose data lie below one node at or below the depth limit" in {
    val spark = getSpark
    /* all data below node 8 (depth 3 >= depth limit 2), total count 3 <= count limit 3 */
    val rdd = spark.sparkContext.parallelize(leaves(32, 33, 35), 1)
    val merged = mergeLeavesRDD(rdd, 3L, 2).toVector
    merged shouldEqual Vector((tn(1), 3L))
  }

  it should "not emit overlapping cells when two partitions each end with a single subtree" in {
    val spark = getSpark
    /* partition 0: leaves 16, 17 (below node 4); partition 1: leaves 28, 30 (below node 7) */
    val rdd = spark.sparkContext.parallelize(leaves(16, 17, 28, 30), 2)
    rdd.glom.collect.map(_.toVector).toVector shouldEqual Vector(leaves(16, 17), leaves(28, 30))

    /* total count 4 > 3, so the root cannot be a single cell; each half holds 2 */
    val merged = mergeLeavesRDD(rdd, 3L, 2).toVector
    merged shouldEqual Vector((tn(2), 2L), (tn(3), 2L))
  }

  it should "return no cells for an input without partitions" in {
    val spark = getSpark
    mergeLeavesRDD(spark.sparkContext.emptyRDD[(NodeLabel, Count)], 3L, 2).toVector shouldEqual Vector.empty
  }

  it should "merge the two partitions into the root when the total count is within the limit" in {
    val spark = getSpark
    val rdd = spark.sparkContext.parallelize(leaves(16, 17, 28, 30), 2)
    val merged = mergeLeavesRDD(rdd, 4L, 2).toVector
    merged shouldEqual Vector((tn(1), 4L))
  }
}
