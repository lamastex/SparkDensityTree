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

import org.scalatest.{ FlatSpec, Matchers }

import co.wiklund.disthist._
import co.wiklund.disthist.NodeLabelFunctions._

/**
 * leftRightOrd must be a lawful total order on all node labels, including pairs where one
 * label is an ancestor of the other. It is the pre-order of the tree: an ancestor comes
 * before its descendants, and otherwise the label in the left subtree of the closest
 * common ancestor comes first.
 */
class NodeLabelOrderTests extends FlatSpec with Matchers {

  /* All labels of depth 0 to 5: 1, 2, ..., 63 */
  private val labels: Vector[NodeLabel] = (1 until 64).map(NodeLabel(_)).toVector

  /* The comparison at c0a1837, kept here to check that antichains are unchanged */
  private def oldCompare(a: NodeLabel, b: NodeLabel): Int =
    if (a == b) 0 else if (isLeftOf(a, b)) -1 else +1

  private def sign(x: Int): Int = if (x < 0) -1 else if (x > 0) 1 else 0

  private def cmp(a: NodeLabel, b: NodeLabel): Int = sign(leftRightOrd.compare(a, b))

  "leftRightOrd" should "be antisymmetric on all pairs up to depth 5" in {
    for (a <- labels; b <- labels) {
      assert(cmp(a, b) == -cmp(b, a), s"compare($a, $b) = ${cmp(a, b)} but compare($b, $a) = ${cmp(b, a)}")
      assert((cmp(a, b) == 0) == (a == b), s"compare($a, $b) = ${cmp(a, b)}")
    }
  }

  it should "be transitive on all triples up to depth 5" in {
    for (a <- labels; b <- labels; c <- labels) {
      if (cmp(a, b) <= 0 && cmp(b, c) <= 0) {
        assert(cmp(a, c) <= 0, s"$a <= $b and $b <= $c but not $a <= $c")
      }
    }
  }

  it should "agree with the old comparison when neither label is an ancestor of the other" in {
    for (a <- labels; b <- labels) {
      if (!isAncestorOf(a, b) && !isAncestorOf(b, a)) {
        cmp(a, b) shouldEqual oldCompare(a, b)
      }
    }
  }

  it should "put an ancestor before its descendants" in {
    for (a <- labels; b <- labels) {
      if (isAncestorOf(a, b)) {
        cmp(a, b) shouldEqual -1
        cmp(b, a) shouldEqual 1
      }
    }
  }

  it should "sort all labels up to depth 5 into the pre-order of the tree" in {
    def preOrder(lab: NodeLabel): Vector[NodeLabel] =
      if (lab.depth == 5) Vector(lab)
      else lab +: (preOrder(lab.left) ++ preOrder(lab.right))

    val expected = preOrder(NodeLabel(1))
    expected.length shouldEqual 63
    scala.util.Random.shuffle(labels).sorted(leftRightOrd) shouldEqual expected
    labels.sorted(leftRightOrd) shouldEqual expected
  }
}
