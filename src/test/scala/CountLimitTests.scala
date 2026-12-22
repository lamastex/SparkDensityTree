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
import org.apache.spark.SparkException
import org.apache.spark.sql.SparkSession
import org.apache.spark.util.LongAccumulator

import org.scalatest.{ BeforeAndAfterAll, FlatSpec, Matchers }

import co.wiklund.disthist._
import co.wiklund.disthist.Types._
import co.wiklund.disthist.MergeEstimatorFunctions._

/**
 * Every cell given to the merge must have a count within the count limit, the first cell
 * of a walk included. Before, only the cells after the first one were checked, so an
 * over-full first cell (or the only cell of a partition) went through silently.
 */
class CountLimitTests extends FlatSpec with Matchers with BeforeAndAfterAll {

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
  private val overFull = "exceeded the countLimit"

  private def walk(cells: Vector[(Int, Long)], countLimit: Count, depthLimit: Depth): Vector[(NodeLabel, Count)] =
    maximalCountSubtreeGeneration(cells.map(t => (tn(t._1), t._2)).toIterator, new LongAccumulator, countLimit, depthLimit).toVector

  "maximalCountSubtreeGeneration" should "reject an over-full first cell" in {
    val e = intercept[IllegalArgumentException] {
      walk(Vector((16, 5L), (17, 1L), (28, 1L)), 3L, 2)
    }
    e.getMessage should include (overFull)
  }

  it should "reject an over-full first cell when the next merge is refused at the depth limit" in {
    /* join(16, 28) = 1 is above depth limit 2, so the walk refuses the merge and starts a new subtree */
    val e = intercept[IllegalArgumentException] {
      walk(Vector((16, 5L), (28, 1L)), 3L, 2)
    }
    e.getMessage should include (overFull)
  }

  it should "reject a single over-full cell" in {
    val e = intercept[IllegalArgumentException] {
      walk(Vector((16, 5L)), 3L, 2)
    }
    e.getMessage should include (overFull)
  }

  it should "still reject an over-full later cell" in {
    val e = intercept[IllegalArgumentException] {
      walk(Vector((16, 1L), (28, 5L)), 3L, 2)
    }
    e.getMessage should include (overFull)
  }

  it should "accept a first cell exactly at the count limit" in {
    walk(Vector((16, 3L), (28, 1L)), 3L, 2) shouldEqual Vector((tn(4), 3L), (tn(7), 1L))
  }

  "mergeLeavesRDD" should "reject a partition whose only cell is over-full" in {
    val spark = getSpark
    /* partition 0: one over-full cell; partition 1: a cell within the limit */
    val rdd = spark.sparkContext.parallelize(Vector((tn(16), 5L), (tn(28), 1L)), 2)
    rdd.glom.collect.map(_.length).toVector shouldEqual Vector(1, 1)
    val e = intercept[SparkException] {
      mergeLeavesRDD(rdd, 3L, 2)
    }
    e.getMessage should include (overFull)
  }
}
