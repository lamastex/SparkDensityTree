/**************************************************************************
 * Copyright 2022 Johannes Graner, 2023 Axel Sandstedt, 2026 Raazesh Sainudiin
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

/**
 * ---------------------- Distributed Yatracos Set Calculations ---------------------
 *
 * We start by noting that calculating the following part in Delta_theta is not hard!
 * 
 * 	INTEGRAL[A_(phi,eta)] f_theta dx,   A_(phi,eta) := Yatracos set {f_phi > f_eta}.
 * 
 * For any chosen k histograms, this requires O(k^3 * n) computations, n = |CRP.size|
 * since any such A is the union of a set of leaves L_i. Thus, whenever we pass over
 * a leaf L_i in our linear traversal of all leaves in the CRP, we simply note which
 * Yatracos sets the leaf belongs to, and calculate
 * 
 * 	INTEGRAL[L_i] f_theta dx
 * 
 * Since all leaves are disjoint, we have that 
 * 	
 * 	INTEGRAL[A(phi,eta)] f_theta dx 
 * 		= INTEGRAL[Union_i L_i] f_theta dx
 * 		= SUM_i [INTEGRAL[L_i] f_theta dx]
 * 	
 * Therefore, the calculation of the integral can be done fully distributed in a
 * map-reduce operation, where every worker can calculate all the local intergrals
 * of its leaves (of the finest histogram) and the sum of the final sums from each 
 * worker. This will probably only affect the performance of the MDE method if the 
 * histogram is really large; so it might not be to important to make it distributed. 
 * Nonetheless, it can be done fast, and also seperated from the larger performance
 * hog; namely the calculations of the empirical measure over A_(phi,eta).
 * 
 * The biggest win we can achieve here is to remove worker communications + improve
 * the time complexity for creating the first validation (leaves,counts) at the CRP
 * -depth + reusing created validation (leaves, counts):
 * 
 * (1) First iteration pass of computational complexity O(k^2 * v) where v is the length
 *     of the validation (leaves, counts).
 * 
 * (2) In any successive iteration, use the validation (leaves, counts) generated at 
 *     the CRP-depth in the previous iteration as an intermediate validation 
 *     (leaves,counts), instead of starting over from the beginning with the original
 *     validation (leaves,counts).
 * 
 * This will only require us to apply a local sort within the validationRDD
 * partitions as a pre-processing step for the algorithm. Then, only the first iteration
 * (1) should be of any larger cost while iterations in (2) should be quicker.
 * By applying these array iteration algorithms, we only have to store the crp 
 * we are considering + any validation leaves found outside the crp's leaves,
 * and for any RDD data, we can make the partitions as refined as need be so that they
 * can be stored in main-memory as well. The original partitions should work though,
 * since we could apply the splits and hold the partitions in memory at the start of
 * the estimation procedure.
 * 
 * In the algorithm yatracosSetsValidationCount each worker will pass through, from left
 * to right, both the validation leaves (which it owns) and the whole finest histogram.
 * The empirical measure's value is simply
 * 
 * 	 #{ A_(phi,eta) count }     SUM_T #{ Worker T's count in A_(phi,eta) }
 * 	------------------------ = --------------------------------------------.
 * 	 #{ Validation count }               #{ Validation count }
 * 
 * Again this is simply can be viewed as a map-reduce operation, similar to the first
 * sum of integrals.
 */

package co.wiklund.disthist

import math.{min, max, abs}

import org.apache.spark.broadcast.Broadcast
import org.apache.spark.util.LongAccumulator
import org.apache.spark.sql.{ SparkSession }
import org.apache.spark.rdd.RDD
import org.apache.spark.storage.StorageLevel

import Types._
import HistogramUtilityFunctions._
import HistogramFunctions._
import LeafMapFunctions._
import SubtreePartitionerFunctions._
import NodeLabelFunctions._

object MDEFunctions {

  private def getSpark: SparkSession = {
    val sparkOpt = org.apache.spark.sql.SparkSession.getActiveSession
    if (sparkOpt.isEmpty) throw new IllegalArgumentException("Make sure Spark is running!")
    sparkOpt.get
  }

  /**
   * spacedBacktrack - Backtrack from finest histogram to evenly spaced coarser histograms which are to be considered in the iteration's MDE calculations. 
   *
   * @param hist - The finest histogram under consideration
   * @param startIndex - The new finest histogram's index relative to hist
   * @param stopIndex - The most coarsest histogram's index relative to hist under consideration
   * @param stepSize - The number of splits between the generated histograms (at least 1)
   * @param verbose - Verbose printing of the process
   * @param prio - The priority function used in backtracking the histogram
   *
   * @return A set of evenly spaced histograms along the search path.
   */
  def spacedBacktrack(
    hist: Histogram, 
    startIndex: Int, 
    stopIndex: Int, 
    stepSize: Int, 
    verbose: Boolean = false, 
    prio: PriorityFunction[Count] = {case (_, c, _) => c }
  ): Vector[Histogram] = {
    /* With stepSize = 0 the loop counting the backtracks below never ends */
    require(stepSize >= 1, s"spacedBacktrack needs stepSize >= 1, but stepSize = $stepSize.")
    //val backtrackedSpaced = hist.backtrack(prio).zipWithIndex.drop(startIndex).filter{ case (_, i) => (i - startIndex) % stepSize == 0}.takeWhile(_._2 <= stopIndex).map(_._1)

    var startHist = startIndex match {
      case 0 => hist
      case _ => hist.backtrackNumSteps(prio, startIndex)
    }

    var index = startIndex
    var numBacktracks = 0
    /* May not go furter than stopindex, but must also not merge further than root */
    val lim = min(stopIndex, startHist.counts.vals.length-1)
    while (index + (numBacktracks + 1) * stepSize <= lim) {
      numBacktracks += 1
    }

    var backtrackedSpaced : Array[Histogram] = new Array(numBacktracks + 1)
    backtrackedSpaced(0) = hist
    for (i <- 1 until backtrackedSpaced.length) {
      backtrackedSpaced(i) = backtrackedSpaced(i-1).backtrackNumSteps(prio, stepSize)
    }
 
    if (verbose) {
      val initialSize = hist.counts.leaves.length
      println(s"Backtracking from histogram of size ${initialSize}.")
      println(s"Expected result: histograms of size ${initialSize - stopIndex} to ${initialSize - startIndex} with step size $stepSize.")
      print("progress: ")
      backtrackedSpaced.foreach(h => print(s"${h.counts.leaves.length} -> "))
      println("done")
    } 
    backtrackedSpaced.toVector
  }

  def spacedHistToCRP(spacedHists: Iterable[Histogram], verbose: Boolean = false): CollatedHistogram[String] = {
    if (verbose) println(s"Merging ${spacedHists.size} histograms.")
    val spacedCRPs = spacedHists.zipWithIndex.map{ case (hist, i) => toCollatedHistogram[String](hist, s"$i") }
    if (verbose) print(s"progress: ${spacedCRPs.head.keySet.toVector.head}")
    val mergedCRPs = spacedCRPs.reduce[CollatedHistogram[String]]{ case (h1, h2) =>
      if (verbose) print(s", ${h2.keySet.toVector.head}")
      h1 collateNested h2
    }
    if (verbose) println
    mergedCRPs
  }

  @deprecated("Possibly bug filled, used in old getMDE version")
  def getDelta(crp: CollatedHistogram[String], validationHist: Histogram, verbose: Boolean = false): Vector[(String, Double)] = {
    // Spark must be running
    val spark = getSpark   
    import spark.implicits._
    val numPartitions = spark.conf.get("spark.default.parallelism").toInt
    
    // keys are indices of histograms
    val crpKeys = crp.keySet.toVector.sortBy(_.toInt)
    
    if (verbose) println("Finding Yatracos Sets")
    
    // Find the Yatracos sets corresponding to all pairs of histograms
    val yatracosSets = {
      val crpDensVector = crp.densities.toIterable.toVector
      //val tmp = crp.keySet.toVector.flatMap(i => crpKeys.drop(i.toInt + 1).map((i,_)))
      //val upper =  tmp.map{ case (theta1, theta2) =>
      //  val keys = Set(theta1, theta2)
      //  (theta1, theta2) -> crpDensVector.filter{ case (_, densMap) => densMap(theta1)._1 > densMap(theta2)._1 }.map{case (node, _) => node}
      //}
      //val lower =  tmp.map{ case (theta1, theta2) =>
      //  val keys = Set(theta2, theta1)
      //  (theta2, theta1) -> crpDensVector.filter{ case (_, densMap) => densMap(theta2)._1 > densMap(theta1)._1 }.map{case (node, _) => node}
      //}
      //upper ++ lower
      crp.keySet.toVector.flatMap(i => crpKeys.drop(i.toInt + 1).map((i,_))).map{ case (theta1, theta2) =>
        val keys = Set(theta1, theta2)
        (theta1, theta2) -> crpDensVector.filter{ case (_, densMap) => densMap(theta1)._1 > densMap(theta2)._1 }.map{case (node, _) => node}
      }
    }
    val yatracosDS = yatracosSets.map{ case (_, set) => set }.toDS.repartition(numPartitions).cache
    yatracosDS.count
    
    if (verbose) println("Broadcasting CRP with validation")
    
    // broadcast variable used in delta calculations.
    // Converted to arrays to avoid serialization issues (although the maps should be serializable...)
    type BCType = Broadcast[Array[(BigInt, Array[(String, Double)])]]
    val crpWithValMapBC: BCType = spark.sparkContext.broadcast(
      crp.collate(validationHist, "val").densities.toMap
        .map{ case (node, densMap) => 
          (node.lab, densMap.mapValues{ case (dens, vol) => dens * vol}.toArray)
        }.toArray
    )
    
    if (verbose) println("Calculating deviations from validation")
    
    // Wrrapped in function due to serialialization issues otherwise...
    /*  Performance Hog! */
    val deviationsFromValidation = { crpWithValMapBC: BCType => 
      yatracosDS.map{ set => 
        val crpWithValMapLocal = crpWithValMapBC.value.map{ case (lab, arr) => (NodeLabel(lab), arr.toMap)}.toMap
        val crpAtSet = crpWithValMapLocal.filterKeys(key => set.contains(key))
        val validationMeasure = crpAtSet.values.map(_.apply("val")).sum
        crpAtSet.values.flatMap(_.toSeq).groupBy(_._1).map{ case (key, vals) => key -> math.abs(vals.unzip._2.sum - validationMeasure)}
      }.collect
    }.apply(crpWithValMapBC)
    
    // Return maximum deviation from validation measure for each histogram
    deviationsFromValidation
      .flatMap(_.filterKeys(_ != "val").toSeq)
      .groupBy(_._1)
      .map{ case (key, devs) => key -> devs.map(_._2).max }
      .toVector.sortBy(_._2)
  }

  /**
   * Old implementation of mdeStep
   */
  @deprecated("Bug in valHist, only used in old getMDE")
  def mdeStepPrime(
    hist: Histogram, 
    validationData: RDD[(NodeLabel, Count)], 
    k: Int, 
    stopSize: Option[Int] = None, 
    verbose: Boolean = false
  ): (Histogram, Histogram) = {
    val spark = getSpark
    import spark.implicits._

    val stopIndex = hist.counts.leaves.length - stopSize.getOrElse(1)
    val stepSize = stopIndex / (k-1)
    if (verbose) println("--- Backtracking histogram ---")
    val backtrackedHist = spacedBacktrack(hist, 0, stopIndex, stepSize, verbose).reverse
    
    if (verbose) println("--- Merging CRPs ---")
    val crp = spacedHistToCRP(backtrackedHist, verbose)
    
    if (verbose) println("--- Computing validation data histogram ---")
    val maxCrpDepth = crp.densities.leaves.map(_.depth).max
    val crpLeafSet = crp.densities.leaves.toSet
    val crpLeafMap = crp.densities.copy(vals = Stream.continually(0).take(crp.densities.leaves.length).toVector)

    //val truncatedValData = validationDS.groupByKey{ case (node, _) => node.truncate(maxCrpDepth) }.mapGroups{ case (anc, nodesAndCounts) => (anc, nodesAndCounts.map{ case (_, count) => count}.sum) }
    
    /* [Performance] Only needs to be done once at the start, we never go deeper than the initial iteration  */
    val truncatedValData = validationData.map(t => (t._1.truncate(maxCrpDepth), t._2)).reduceByKey{(v1,v2) => v1 + v2}

    /* [Performance] Can see big improvements here by using SubtreePartitoning on Validation Data??? */
    val valHist = Histogram(
      hist.tree,
      truncatedValData.map(_._2).reduce(_+_),
      fromNodeLabelMap(
        { leafMap: LeafMap[_] =>
            /* This line is not correct prob? will find tree non ancestor of leaf, gives wrong count at that tree */
            truncatedValData.map(t => { (findSubtree(t._1, leafMap.truncation.leaves), t._2) }).reduceByKey((v1, v2) => v1 + v2)
        }.apply(crpLeafMap)
          .collect.toMap
      )
    )

   /* Old Dataset version (Creates non-correct histograms for some reason) */ 
   /*
    val valHist = Histogram(
      hist.tree,
      truncatedValData.map(_._2).reduce(_+_),
      fromNodeLabelMap(
        { leafMap: LeafMap[_] =>
          truncatedValData.toDS
            .groupByKey(node => leafMap.query((node._1 #:: node._1.ancestors).reverse)._1)
            .mapGroups{ case (node, nodesAndCounts) => (node, nodesAndCounts.map(_._2).sum) }
        }.apply(crpLeafMap)
        .collect.toMap
      )
    )
    */

    if (verbose) println("--- Computing histogram deviations from validation ---")
    /* Giga-hog of performance */
    val validationDeviations = getDelta(crp, valHist, verbose)

    val bestIndex = validationDeviations.head._1.toInt
    val bestHistogram = backtrackedHist(bestIndex)
    val largerThanBest = if (bestIndex < backtrackedHist.length - 1) backtrackedHist(bestIndex + 1) else backtrackedHist.last
    
    if (verbose && bestHistogram.counts.leaves.length == largerThanBest.counts.leaves.length)
      println("WARNING: best histogram is the largest, consider larger larger starting histogram!")

    (bestHistogram, largerThanBest)
  }

  /**
   * yatracosSetsValidationCount - Calculate Local empirical measure Yatracos set counts for validation data and sum up counts using
   *                           accumulators.
   *
   * Kept for existing callers only; mdeStep no longer uses it. Spark applies accumulator updates made inside a
   * transformation (here mapPartitions) once per task execution, so a re-executed task adds its counts again. Use
   * yatracosSetsValidationCountMatrix and sumCountMatrices, which give the same counts on a single execution.
   *
   * @param crpLeaves - sorted leaves of crp
   * @param validationLeaves - sorted leaves of validation data
   * @param crpMaxDepth - The max depth of the CRP
   * @param yatracosCountAccumulators - Accumulators of validation data count for each Yatracos set
   * @return The new mergedValidationLeaves, the validation leaves merged up to the crp's level, or depth.
   */
  @deprecated("Accumulator updates inside a transformation can be counted twice; use yatracosSetsValidationCountMatrix and sumCountMatrices")
  def yatracosSetsValidationCount(crpLeaves : Array[(NodeLabel, Array[Double])], validationLeaves : Iterator[(NodeLabel, Count)], crpMaxDepth : Depth, yatracosCountAccumulators : Array[Array[LongAccumulator]]) : Iterator[(NodeLabel, Count)] = {
    val k = yatracosCountAccumulators.length
    val (mergedLeaves, countMatrix) = yatracosSetsValidationCountMatrix(crpLeaves, validationLeaves, crpMaxDepth, k)
    for (i <- 0 until k) {
      for (j <- (i+1) until k) {
        yatracosCountAccumulators(i)(j).add(countMatrix(i)(j))
        yatracosCountAccumulators(j)(i).add(countMatrix(j)(i))
      }
    }
    mergedLeaves.toIterator
  }

  /**
   * Deprecated alias kept for callers compiled against the pre-rename name (section 9 of CHANGES-2026.md).
   * Forwards to yatracosSetsValidationCount with the same parameter list and behaviour.
   */
  @deprecated("renamed yatracosSetsValidationCount", "0.2.0")
  def scheffeSetsValidationCount(crpLeaves : Array[(NodeLabel, Array[Double])], validationLeaves : Iterator[(NodeLabel, Count)], crpMaxDepth : Depth, sheffeCountAccumulators : Array[Array[LongAccumulator]]) : Iterator[(NodeLabel, Count)] = yatracosSetsValidationCount(crpLeaves, validationLeaves, crpMaxDepth, sheffeCountAccumulators)

  /**
   * TODO(Performance): Can we avoid all the small allocations being tone? Should this not be super fast after 1 merge?
   * yatracosSetsValidationCountMatrix - Calculate one partition's empirical measure Yatracos set counts for validation data,
   *                                    returned as a value (sum the partitions' matrices with sumCountMatrices).
   * @param crpLeaves - sorted leaves of crp
   * @param validationLeaves - sorted leaves of validation data
   * @param crpMaxDepth - The max depth of the CRP
   * @param k - The number of histograms in the CRP
   * @return (the new mergedValidationLeaves, the validation leaves merged up to the crp's level, or depth;
   *          the k x k count matrix, entry (i)(j) being the validation count in the Yatracos set {f_i > f_j})
   */
  def yatracosSetsValidationCountMatrix(crpLeaves : Array[(NodeLabel, Array[Double])], validationLeaves : Iterator[(NodeLabel, Count)], crpMaxDepth : Depth, k : Int) : (Array[(NodeLabel, Count)], Array[Array[Count]]) = {
    var crpIndex = 0
    var mergeIndex = 0
    var mergeValidationLeaves : Array[(NodeLabel, Count)] = new Array(crpLeaves.length)

    var countMatrix : Array[Array[Count]] = Array.ofDim[Count](k,k)

    var leaf : (NodeLabel,Count) = null 
    while (validationLeaves.hasNext) {
      leaf = validationLeaves.next

      /* Find the next crp leaf that our validation leaf is left of. */
      while (crpIndex < crpLeaves.length && !isLeftOf(leaf._1.truncate(crpLeaves(crpIndex)._1.depth), crpLeaves(crpIndex)._1)) {
        crpIndex += 1 
      } 

      /**
       * At this point, leaf will be strictly to the right of crpLeaves(crpIndex-1), 
       * and left (not strictly) of crpLeaves(crpIndex) if crpIndex < crpLeaves.length
       *
       * Check if leaf is in possible Yatracos set
       */
      if (crpIndex < crpLeaves.length && leaf._1.truncate(crpLeaves(crpIndex)._1.depth) == crpLeaves(crpIndex)._1) {
    
        if (mergeIndex > 0 && mergeValidationLeaves(mergeIndex-1)._1 == crpLeaves(crpIndex)._1) {
          mergeValidationLeaves(mergeIndex-1) = (mergeValidationLeaves(mergeIndex-1)._1, mergeValidationLeaves(mergeIndex-1)._2 + leaf._2)
        } else {
          if (mergeIndex >= mergeValidationLeaves.length) {
            var tmp = mergeValidationLeaves
            mergeValidationLeaves = new Array(2 * tmp.length)
            tmp.copyToArray(mergeValidationLeaves)
          }
          mergeValidationLeaves(mergeIndex) = (crpLeaves(crpIndex)._1, leaf._2)
          mergeIndex += 1
        }

        /* Find what Yatracos sets the leaf belongs to and add counts to Partial Yatracos Count Matrix */ 
        for (i <- 0 until k) {
          for (j <- (i+1) until k) {
            if ((crpLeaves(crpIndex)._2)(i) > (crpLeaves(crpIndex)._2)(j)) {
              countMatrix(i)(j) += leaf._2
            } else if ((crpLeaves(crpIndex)._2)(i) < (crpLeaves(crpIndex)._2)(j)) {
              countMatrix(j)(i) += leaf._2
            }
          }
        }
      /* crpLeaves(crpIndex-1) < leaf < crpLeaves(crpIndex) || crpLeaves(LAST) < leaf */
      } else {
        leaf = (leaf._1.truncate(crpMaxDepth), leaf._2)
        if (mergeIndex > 0 && mergeValidationLeaves(mergeIndex-1)._1 == leaf._1) {
          mergeValidationLeaves(mergeIndex-1) = (mergeValidationLeaves(mergeIndex-1)._1, mergeValidationLeaves(mergeIndex-1)._2 + leaf._2)
        } else {
          if (mergeIndex >= mergeValidationLeaves.length) {
            var tmp = mergeValidationLeaves
            mergeValidationLeaves = new Array(2 * tmp.length)
            tmp.copyToArray(mergeValidationLeaves)
          }
          mergeValidationLeaves(mergeIndex) = leaf
          mergeIndex += 1
        }
      }
    }

    (mergeValidationLeaves.take(mergeIndex), countMatrix)
  }

  /**
   * sumCountMatrices - Sum the partitions' Yatracos set count matrices on the driver. treeAggregate is an action, so
   *                    each partition's matrix is counted once even if its task is executed more than once.
   * @param localCounts - Per-partition results of yatracosSetsValidationCountMatrix
   * @param k - The number of histograms in the CRP
   * @return The k x k matrix of validation counts in the Yatracos sets
   */
  def sumCountMatrices(localCounts : RDD[(Array[(NodeLabel, Count)], Array[Array[Count]])], k : Int) : Array[Array[Count]] = {
    val add = (a : Array[Array[Count]], b : Array[Array[Count]]) => {
      for (i <- 0 until k; j <- 0 until k) {
        a(i)(j) += b(i)(j)
      }
      a
    }
    localCounts.map(_._2).treeAggregate(Array.ofDim[Count](k, k))(add, add)
  }

  /**
   * mdeStep - Find the MDE of the current iteration and keep track of the next set of validationData and new search ranges.
   *
   * @param hist - The most refined histogram under consideration 
   * @param validationData - The validation data to use for the empirical measure
   * @param validationCount - The total count of the validation data
   * @param k - The number of histogram estimates to compare (at least 2)
   * @param stopSize - Roughly the size of the most coarse histogram to consider
   * @param numCores - Number of cores which reduceByKey will use as number of partitions (data will be super small after call, many partitions create very big overhead)
   * @param reduce - Should apply reduceByKey after Yatracos set calculations (Usually only done in first iteration)
   * @param verbose - Verbose output of process
   * @return The best histogram, the finest histogram in the next iterations search range, and the mergedValidationData RDD
   *         to be used in the next iteration.
   */
  def mdeStep(
    hist: Histogram, 
    validationData: RDD[(NodeLabel, Count)], 
    validationCount : Count,
    k: Int, 
    stopSize: Option[Int] = None, 
    numCores : Int, 
    reduce : Boolean,
    verbose: Boolean = false
  ): (Histogram, Histogram, RDD[(NodeLabel, Count)]) = {
    /* Check the inputs first: k = 1 divides by zero below, and a step size of 0 makes spacedBacktrack loop forever */
    require(k >= 2, s"mdeStep compares k histograms and needs k >= 2, but k = $k.")
    val stopIndex = hist.counts.leaves.length - stopSize.getOrElse(1)
    require(stopIndex >= k - 1,
      s"mdeStep needs k - 1 = ${k - 1} backtracking steps between the finest and the coarsest histogram, " +
      s"but a histogram with ${hist.counts.leaves.length} leaves and stop size ${stopSize.getOrElse(1)} leaves only $stopIndex. " +
      "Use a finer histogram or a smaller k.")

    val spark = getSpark
    import spark.implicits._

    val stepSize = stopIndex / (k-1)
    if (verbose) println("--- Backtracking histogram ---")
    val backtrackedHist = spacedBacktrack(hist, 0, stopIndex, stepSize, verbose).reverse
    val h = backtrackedHist.length
    
    if (verbose) println("--- Merging CRPs ---")
    val crp = spacedHistToCRP(backtrackedHist, verbose)

    /* Make two big allocs, setup simple crp format (NodeLabel, Array[density], Volume) */
    var crpLeaves : Array[(NodeLabel, Array[Double])] = new Array(crp.densities.leaves.length)
    var crpValues : Array[Array[Double]] = Array.ofDim[Double](crp.densities.leaves.length, h)
    var maxDepth : Depth = 0
    for (i <- 0 until crpLeaves.length) {
      for (j <- 0 until h) {
        /* index 0 corresponds to finest density, h-1 = coarsest */
        crpValues(i)(h-1-j) = crp.densities.vals(i).apply(s"$j")._1
      }
      crpLeaves(i) = (crp.densities.truncation.leaves(i), crpValues(i))
      maxDepth = max(maxDepth, crpLeaves(i)._1.depth)
    }

    if (verbose) println("--- Calculating Yatracos Set Integrals for histograms ---")
    /**
     * Calculate the Yatracos set integral for every histogram O(k^3 * n). Simply go over every leaf, and check what Yatracos sets that
     * leaf belongs to. For any such Yatracos set, add the integral over the leaf for all histograms to the partial sum representing
     * the integral.
     * TODO(Optimisation): Can be made distributed if need be, would give better numerical accuracy as well? 
     */
    var yatracosIntegrals : Array[Array[Array[Double]]] = Array.ofDim[Double](h,h,h)
    for (l <- 0 until crpLeaves.length) {
      val leaf = crpLeaves(l)
      val volume = crp.tree.volumeAt(leaf._1)
      for (i <- 0 until h) {
        for (j <- (i+1) until h) {
          if (leaf._2(i) > leaf._2(j))  {
            for (t <- 0 until h) {
              yatracosIntegrals(i)(j)(t) += volume * leaf._2(t)
            }
          } else if (leaf._2(i) < leaf._2(j)) {
            for (t <- 0 until h) {
              yatracosIntegrals(j)(i)(t) += volume * leaf._2(t)
            }
          }
        }
      }
    }

    if (verbose) println("--- Calculating empirical measure over Yatracos sets ---")

    
    val broadcastCrpLeaves = spark.sparkContext.broadcast(crpLeaves)

    /**
     * One pass over the validation data: each partition returns its merged validation leaves and its Yatracos set count
     * matrix as values (persisted, so the pass is not repeated). The matrices are summed by an action, so a re-executed
     * task cannot count its partition twice, as it could when the counts were added to accumulators inside mapPartitions.
     */
    val localCounts = validationData.mapPartitions(iter => Iterator(yatracosSetsValidationCountMatrix(broadcastCrpLeaves.value, iter, maxDepth, h)))
                                    .persist(StorageLevel.MEMORY_AND_DISK)
    val yatracosCounts : Array[Array[Count]] = sumCountMatrices(localCounts, h)

    val mergedValidationData = reduce match {
      case true => localCounts.flatMap(_._1.toIterator).reduceByKey((v1, v2) => v1 + v2, numPartitions = numCores)
                                                          .mapPartitions(_.toArray.sortBy(t => t._1)(leftRightOrd).toIterator).persist(StorageLevel.MEMORY_AND_DISK)
      case false => localCounts.flatMap(_._1.toIterator).persist(StorageLevel.MEMORY_AND_DISK)
    }

    /* Materialise the merged validation data before releasing what it is computed from */
    mergedValidationData.count
    localCounts.unpersist()
    validationData.unpersist()
    broadcastCrpLeaves.unpersist()

    var yatracosEmpiricals : Array[Array[Double]] = Array.ofDim[Double](h,h)
    for (i <- 0 until h) {
      for (j <- (i+1) until h) {
        yatracosEmpiricals(i)(j) = yatracosCounts(i)(j).toDouble / validationCount
        yatracosEmpiricals(j)(i) = yatracosCounts(j)(i).toDouble / validationCount
      }
    }

    if (verbose) {
      yatracosEmpiricals.foreach(line => {
        for (i <- 0 until h) {
          print(line(i) + " ")
        }
        println("")
      })
    }

    if (verbose) println("--- Finding the Minimum Delta  ---")
    var deltas : Array[Double] = new Array(h)
    for (i <- 0 until h) {
      for (j <- (i+1) until h) {
        for (t <- 0 until h) {
          var distance = abs(yatracosIntegrals(i)(j)(t) - yatracosEmpiricals(i)(j))
          deltas(t) = max(distance, deltas(t))
          distance = abs(yatracosIntegrals(j)(i)(t) - yatracosEmpiricals(j)(i))
          deltas(t) = max(distance, deltas(t))
        }
      }
    }

    /* indices are reversed because we sorted the densities in the vector according to bottom->top */
    deltas = deltas.reverse
    var mdeIndex = 0 
    for (i <- 1 until h) {
      if (deltas(i) < deltas(mdeIndex)) {
        mdeIndex = i
      }
    }

    val bestHistogram = backtrackedHist(mdeIndex)
    val largerThanBest = if (mdeIndex < backtrackedHist.length - 1) backtrackedHist(mdeIndex + 1) else backtrackedHist.last
    
    (bestHistogram, largerThanBest, mergedValidationData)
  }

  @deprecated("Old, buggy and slower version of getMDE")
  def getMDEPrime(
    hist: Histogram, 
    validationData: RDD[(NodeLabel, Count)], 
    k: Int, 
    verbose: Boolean = false
  ): Histogram = {
    var stopSize = Option.empty[Int]
    if (verbose) println(s"----- Starting MDE search with step size $k and total leaf count ${hist.counts.leaves.length} -----")
    var bestAndLarger = mdeStepPrime(hist, validationData, k, stopSize, verbose)
    var sizeDiff = bestAndLarger._2.counts.leaves.length - bestAndLarger._1.counts.leaves.length
    while (sizeDiff > k/2) {
      if (verbose) println(s"----- Current size difference: $sizeDiff -----")
      stopSize = Some(bestAndLarger._2.counts.leaves.length - 2 * sizeDiff)
      bestAndLarger = mdeStepPrime(bestAndLarger._2, validationData, k, stopSize, verbose)
      sizeDiff = bestAndLarger._2.counts.leaves.length - bestAndLarger._1.counts.leaves.length
    }
    
    if (sizeDiff > 1) {
      if (verbose) println(s"----- Final step with size difference $sizeDiff -----")
      stopSize = Some(bestAndLarger._2.counts.leaves.length - 2 * sizeDiff)
      bestAndLarger = mdeStepPrime(bestAndLarger._2, validationData, sizeDiff * 2 + 1, stopSize, verbose)
    }
    
    bestAndLarger._1
  }
  /**
   * getMDE - Find the minimum distance estimate of an adaptive search within the path of increasingly more refined histograms, 
   *          with hist being the most refined histogram. 
   *
   * @param hist - The most refined histogram on the search path
   * @param validationData - The validation data to be used in finding a MDE in each search iteration.
   * @param validationCount - The total count of the validation data
   * @param k - The number of histograms to consider every iteration (at least 4, and at most the number of leaves of hist)
   * @parma numCores - The number of cores of the cluster (reduceByKey will need this)
   * @param verbose - Verbose printing of process
   *
   * @return The final non-normalized MDE from the whole adaptive search.
   */
  def getMDE(
    hist: Histogram, 
    validationData: RDD[(NodeLabel, Count)], 
    validationCount: Count, 
    k: Int, 
    numCores : Int,
    verbose: Boolean = false
  ): Histogram = {
    /**
     * Each step searches 2 * sizeDiff splits with step size (2 * sizeDiff) / (k-1), and the next sizeDiff is that step
     * size, which is smaller than sizeDiff only for k >= 4. For k = 3 it equals sizeDiff, so unless the finest histogram
     * wins the loop below never ends; for k = 2 it doubles; for k = 1 mdeStep divides by zero.
     */
    require(k >= 4, s"getMDE needs k >= 4 histograms per search step, but k = $k.")
    require(hist.counts.leaves.length >= k,
      s"getMDE needs a starting histogram with at least k = $k leaves, but it has ${hist.counts.leaves.length}.")

    var stopSize = Option.empty[Int]
    val reduce = true
    val noReduce = false

    if (verbose) println(s"----- Starting MDE search with step size $k and total leaf count ${hist.counts.leaves.length} -----")

    var result : (Histogram, Histogram, RDD[(NodeLabel,Count)]) =
      mdeStep(hist, validationData.mapPartitions(_.toArray.sortBy(t => t._1)(leftRightOrd).toIterator), validationCount, k, stopSize, numCores, reduce, verbose)
    var best = result._1
    var largest = result._2
    var mergedValidationData = result._3
    var sizeDiff = largest.counts.leaves.length - best.counts.leaves.length
    if (verbose && sizeDiff == 0) {
      println("WARNING: best histogram is the largest, consider larger starting histogram!")
    }


    while (sizeDiff > k/2) {
      if (verbose) println(s"----- Current size difference: $sizeDiff -----")
      stopSize = Some(largest.counts.leaves.length - 2 * sizeDiff)
      result = mdeStep(largest, mergedValidationData, validationCount, k, stopSize, numCores, noReduce, verbose)
      best = result._1
      largest = result._2
      mergedValidationData = result._3
      sizeDiff = largest.counts.leaves.length - best.counts.leaves.length
    }
    
    if (sizeDiff > 1) {
      if (verbose) println(s"----- Final step with size difference $sizeDiff -----")
      stopSize = Some(largest.counts.leaves.length - 2 * sizeDiff)
      result = mdeStep(largest, mergedValidationData, validationCount, sizeDiff * 2 + 1, stopSize, numCores, noReduce, verbose)
      best = result._1
      largest = result._2
      mergedValidationData = result._3
    }
    
    mergedValidationData.unpersist()
    best
  }
}
