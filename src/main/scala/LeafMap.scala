/**************************************************************************
 * Copyright 2017 Tilo Wiklund, 2022 Johannes Graner, 2023 Axel Sandstedt, 2026 Raazesh Sainudiin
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

package co.wiklund.disthist

import scala.reflect.ClassTag

import Types._

import NodeLabelFunctions._
import TruncationFunctions._

/**
 * LeafMap - Special map from histogram leaves to a set of values. A leaf's value, if it exist in the histogram,
 *           can be queried by the query method. 
 *
 * truncation - the leaves that are mapped to some value
 * vals - The set of values
 */
case class LeafMap[A:ClassTag](truncation : Truncation, vals : Vector[A]) extends Serializable {

  def query(labs : Walk) : (NodeLabel, Option[A]) = {
    val (at, ss) = truncation.descendUntilLeafWhere(labs)
    if(ss.isEmpty) (at, None) else (at, Some(vals(ss.lower)))
  }

  def toIterable() : Iterable[(NodeLabel, A)] = truncation.leaves.zip(vals)

  def restrict(ss : Subset) : LeafMap[A] =
    LeafMap(truncation.restrict(ss), vals.slice(ss.lower, ss.upper))

  def size() : Int = vals.size

  def slice(ss : Subset) : Iterator[A] = vals.slice(ss.lower, ss.upper).toIterator

  /**
    * merges tree upwards
    *
    * @param at node to merge at. All leaves that are descendents are merged
    * @param op the merging operation (e.g. `_ + _` for counts)
    * @return (lowest merged index, merged LeafMap)
    */
  def mergeSubtreeWithIdx(at : NodeLabel, op : (A, A) => A) : (Option[Int], LeafMap[A]) = {
    val ss = truncation.subtree(at)
      if(ss.size == 0) (none(), this)
      else {
        val oldLeaves : Vector[NodeLabel] = truncation.leaves
        var newLeaves : Array[NodeLabel] = Array.fill(oldLeaves.size - ss.size + 1)(rootLabel)
        oldLeaves.slice(0, ss.lower).copyToArray(newLeaves)
        oldLeaves.slice(ss.upper, oldLeaves.length).copyToArray(newLeaves, ss.lower+1)
        newLeaves(ss.lower) = at

        val newTruncation = Truncation(newLeaves.toVector)

        val oldVals : Vector[A] = vals
        var newVals : Array[A] = Array.fill(oldVals.size - ss.size + 1)(vals(0))
        oldVals.slice(0, ss.lower).copyToArray(newVals)
        oldVals.slice(ss.upper, oldVals.length).copyToArray(newVals, ss.lower+1)
        newVals(ss.lower) = slice(ss).reduce(op)

        (some(ss.lower), LeafMap(newTruncation, newVals.toVector))
      }
    }

  /**
    * merges tree upwards
    *
    * @param at node to merge at. All leaves that are descendents are merged
    * @param op the merging operation (e.g. `_ + _` for counts)
    * @return (merged parent of `at`, merged LeafMap)
    */
    def mergeSubtreeCheckCherry(at : NodeLabel, op : (A, A) => A) : (Option[(NodeLabel, A)], LeafMap[A]) = {
      val (idxOpt, t) = mergeSubtreeWithIdx(at, op)
      idxOpt match {
        case None => (None, t)
        case Some(idx) =>
          t.truncation.cherryAtIdx(idx) match {
            case None => (None, t)
            case Some(vs) => {
              val lab = t.truncation.leaves(vs(0))
              if(lab == rootLabel)
                (none(), t)
              else
                (some((lab.parent, vs.map(t.vals(_)).reduce(op))), t)
            }
          }
      }
    }

    def cherries(op : (A, A) => A) : Iterator[(NodeLabel, A)] =
      truncation.cherries().map(x => (truncation.leaves(x(0)).parent, x.map(vals(_)).reduce(op)))

  /**
    * merges tree upwards
    *
    * @param at node to merge at. All leaves that are descendents are merged
    * @param op the merging operation (e.g. `_ + _` for counts)
    * @return merged LeafMap
    */
    def mergeSubtree(at : NodeLabel, op : (A, A) => A) : LeafMap[A] =
      mergeSubtreeWithIdx(at, op)._2

    def leaves() : Vector[NodeLabel] = truncation.leaves

    def toMap() : Map[NodeLabel, A] =
      toIterable().toMap

    // TODO: Figure out if this can be done more efficently
    /**
      * internal nodes and their merged values
      *
      * @param base neutral element of merging operation s.t. `op(base, a) = a = op(a, base)`
      * @param op the merging operation
      * @return
      */
    def internal(base : A, op : (A, A) => A) : Stream[(NodeLabel, A)] = {
      def go(lab : NodeLabel, bound : Subset) : (A, Stream[(NodeLabel, A)]) = {
        val newBound = truncation.subtreeWithin(lab, bound)
        if(newBound.size == 0)
          (base, Stream.empty)
        else if(newBound.size == 1 && truncation.leaves(newBound.lower) == lab)
          (vals(newBound.lower), Stream.empty)
        else {
          val (lacc, lseq) = go(lab.left, newBound)
          val (racc, rseq) = go(lab.right, newBound)
          val acc = op(lacc, racc)
          (acc, (lab, acc) #:: lseq #::: rseq)
        }
      }
      go(rootLabel, truncation.allNodes)._2
    }

    def minimalCompletionNodes() : Stream[(NodeLabel, Option[A])] = {
      // Figure out scalas weird do-notation equivalent
      truncation.minimalCompletionNodes().map {
        case (lab, None) => (lab, none())
        case (lab, Some(i)) => (lab, some(vals(i)))
      }
    }
}

object LeafMapFunctions {
  def fromNodeLabelMap[A:ClassTag](xs : Map[NodeLabel, A]) : LeafMap[A] = {
    val (labs, vals) = xs.toVector.sortWith({case(x,y) => isStrictLeftOf(x._1, y._1)}).unzip
    LeafMap(Truncation(labs), vals)
  }

  def fringes[A](f : LeafMap[A], t : Truncation) : LeafMap[LeafMap[A]] =
    LeafMap(t, t.leaves.map({ case x => f.restrict(f.truncation.subtree(x)) }))

  // // TODO: WARNING, DOES *NOT* CHECK that the input is coherent (i.e. that the
  // // value below a node is a tree below that node)
  // def joinLeafMap[A:ClassTag](f : LeafMap[LeafMap[A]]) : LeafMap[A] =
  //   LeafMap( Truncation(f.vals.map(_.truncation.leaves).fold(Vector())(_++_)),
  //            f.vals.map(_.vals).fold(Vector())(_++_)    )

  // TODO: Warning does not check that things are ordered coherently!
  def concatLeafMaps[A:ClassTag](f : Vector[LeafMap[A]]) : LeafMap[A] =
    LeafMap( Truncation(f.map(_.truncation.leaves).fold(Vector())(_++_)),
             f.map(_.vals).fold(Vector())(_++_)    )

  /**
   * liesAtOrBelow - True when every leaf of finer is equal to, or a descendant of, some leaf of coarser. One pass over
   *                 both left-to-right ordered leaf lists: a leaf of coarser that is strictly left of the current leaf
   *                 of finer cannot hold it or any later leaf of finer.
   */
  def liesAtOrBelow(finer: Truncation, coarser: Truncation): Boolean = {
    val f = finer.leaves
    val c = coarser.leaves
    var j = 0
    var i = 0
    while (i < f.length) {
      while (j < c.length && isStrictLeftOf(c(j), f(i))) {
        j += 1
      }
      if (j == c.length || !(c(j) == f(i) || isAncestorOf(c(j), f(i)))) {
        return false
      }
      i += 1
    }
    true
  }

  def mrpTransform[A, B:ClassTag](leafMap: LeafMap[A], f: A => B): LeafMap[B] = {
    leafMap.copy(vals = leafMap.vals.map(f))
  }

  def mrpOperate[A:ClassTag](leafMap1: LeafMap[A], leafMap2: LeafMap[A], op: (A, A) => A, base: A, nested: Boolean = false): LeafMap[A] = {

    val unionLeaves = if (nested) {
      /**
       * Decide which operand is finer by containment, not by guessing: the finer one is the one whose every leaf lies
       * at or below a leaf of the other. The number of leaves cannot tell (the coarser one may hold more empty cells),
       * and comparing the two leaf lists index by index misses the relation once lone-child lifts misalign them.
       * Operands that are not nested get the general union.
       */
      val t1 = leafMap1.truncation
      val t2 = leafMap2.truncation
      if (liesAtOrBelow(t2, t1))
        rpUnionNested(t2, t1).leaves
      else if (liesAtOrBelow(t1, t2))
        rpUnionNested(t1, t2).leaves
      else
        rpUnion(t1, t2).leaves
    } else
      rpUnion(leafMap1.truncation, leafMap2.truncation).leaves

    val operatedVals = unionLeaves.foldLeft((Vector.empty[A], leafMap1.leaves zip leafMap1.vals, leafMap2.leaves zip leafMap2.vals)){ case ((acc, l1, l2), newNode) => 
      val v1OptIndex = l1.indexWhere{ case(node, _) => node == newNode || isAncestorOf(node, newNode) } match {
        case -1 => None
        case i  => Some(i)
      }
      val v2OptIndex = l2.indexWhere{ case(node, _) => node == newNode || isAncestorOf(node, newNode) } match {
        case -1 => None
        case i  => Some(i)
      }

      val newv = (v1OptIndex, v2OptIndex) match {
        case (Some(i), None) => op(l1(i)._2, base)
        case (None, Some(i)) => op(base, l2(i)._2)
        case (Some(i), Some(k)) => op(l1(i)._2, l2(k)._2)
        case _ => throw new IllegalArgumentException(s"should not happen \n attempted to operate on ${l1.map(_._1).take(1000)} and \n ${l2.map(_._1).take(1000)} \n with newNode $newNode")
      }

      def newIter1 = v1OptIndex match {
        case None => l1
        case Some(i) => if (l1(i)._1 == newNode) l1.drop(i+1) else l1
      }

      def newIter2 = v2OptIndex match {
        case None => l2
        case Some(i) => if (l2(i)._1 == newNode) l2.drop(i+1) else l2
      }

      ( acc :+ newv, 
        if (l1.isEmpty) l1 else newIter1, 
        if (l2.isEmpty) l2 else newIter2 
      )
    }._1

    LeafMap(Truncation(unionLeaves), operatedVals)
  }
}

import LeafMapFunctions._
