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

import org.apache.spark.rdd.RDD

import org.scalatest.{ FlatSpec, Matchers }

import co.wiklund.disthist._
import co.wiklund.disthist.Types._
import co.wiklund.disthist.SpatialTreeFunctions._
import co.wiklund.disthist.MDEFunctions._

/**
 * Input checks of the MDE search. The checks run before any Spark work, so these tests
 * need no Spark session and pass no validation data (null). The messages are checked so
 * that the exception cannot come from somewhere else (for instance "Make sure Spark is
 * running!", which is also an IllegalArgumentException).
 */
class MDEInputChecksTests extends FlatSpec with Matchers {

  private val tree = widestSideTreeRootedAt(Rectangle(Vector(0.0), Vector(1.0)))

  /* A histogram with n leaves at depth 6 (n <= 64), one point in each. */
  private def histWithLeaves(n: Int): Histogram = {
    val leaves = (64 until 64 + n).map(NodeLabel(_)).toVector
    Histogram(tree, n.toLong, LeafMap(Truncation(leaves), Vector.fill(n)(1L)))
  }

  private val noData: RDD[(NodeLabel, Count)] = null

  "getMDE" should "reject k = 3, for which the search can loop forever" in {
    val e = intercept[IllegalArgumentException] {
      getMDE(histWithLeaves(32), noData, 32L, 3, 1)
    }
    e.getMessage should include ("k >= 4")
  }

  it should "reject k = 2 and k = 1" in {
    for (k <- Vector(2, 1)) {
      val e = intercept[IllegalArgumentException] {
        getMDE(histWithLeaves(32), noData, 32L, k, 1)
      }
      e.getMessage should include ("k >= 4")
    }
  }

  it should "reject a starting histogram with fewer than k leaves" in {
    val e = intercept[IllegalArgumentException] {
      getMDE(histWithLeaves(3), noData, 3L, 4, 1)
    }
    e.getMessage should include ("at least k = 4 leaves")
  }

  "mdeStep" should "reject k = 1, which divides by zero" in {
    val e = intercept[IllegalArgumentException] {
      mdeStep(histWithLeaves(8), noData, 8L, 1, None, 1, true)
    }
    e.getMessage should include ("k >= 2")
  }

  it should "reject too few leaves for k histograms (a step size of 0)" in {
    /* 3 leaves, stop size 1: only 2 merges are available, but k = 4 needs 3 */
    val e = intercept[IllegalArgumentException] {
      mdeStep(histWithLeaves(3), noData, 3L, 4, None, 1, true)
    }
    e.getMessage should include ("backtracking steps")
  }

  "spacedBacktrack" should "reject a step size of 0, for which it loops forever" in {
    val e = intercept[IllegalArgumentException] {
      spacedBacktrack(histWithLeaves(8), 0, 7, 0)
    }
    e.getMessage should include ("stepSize")
  }
}
