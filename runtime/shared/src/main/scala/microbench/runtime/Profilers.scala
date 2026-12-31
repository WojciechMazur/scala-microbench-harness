/*
 * This code is free software; you can redistribute it and/or modify it
 * under the terms of the GNU General Public License version 2 only, as
 * published by the Free Software Foundation.  The copyright holders
 * designate this particular file as subject to the "Classpath" exception
 * as provided in the LICENSE file that accompanied this code.
 *
 * This code is distributed in the hope that it will be useful, but WITHOUT
 * ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
 * FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License
 * version 2 for more details (a copy is included in the LICENSE file that
 * accompanied this code).
 *
 * You should have received a copy of the GNU General Public License version
 * 2 along with this work; if not, write to the Free Software Foundation,
 * Inc., 51 Franklin St, Fifth Floor, Boston, MA 02110-1301 USA.
 */
package microbench.runtime

import java.util.Arrays

import org.openjdk.jmh.results.AggregationPolicy

/** A profiler's result for one iteration, as JMH's `ScalarResult`. */
final case class ProfilerResult(
    label: String,
    value: Double,
    unit: String,
    policy: AggregationPolicy,
    detail: String = ""
)

object ProfilerResult:
  /** Results a worker may report for one iteration, over all profilers. */
  val MaxPerIteration = 100000

/** A profiler attached to one trial. Iteration hooks run on the coordinator, worker hooks on each worker. */
trait ProfilerSession:
  def workerStart(worker: Int): Unit = ()
  def workerStop(worker: Int): Unit = ()
  def iterationStart(measurement: Boolean): Unit = ()

  /** @param allOperations operations of the iteration, including those after the measurement stopped */
  def iterationStop(allOperations: Long): Vector[ProfilerResult]

  /** Results known only after the trial, by iteration index or [[ProfilerSession.Last]]. */
  def trialStop(): Map[Int, Vector[ProfilerResult]] = Map.empty

object ProfilerSession:
  /** The last measured iteration. */
  val Last: Int = -1

/** A profiler selected with `-prof name[:option=value;...]`. */
trait Profiler:
  def name: String
  def description: String

  /** Why the profiler cannot run on this platform, or `None` when it can. */
  def unsupported: Option[String] = None

  /** Options this profiler accepts, with their descriptions. */
  def options: Vector[(String, String)] = Vector.empty

  /** Notes printed once per run when the profiler is used, such as results this platform cannot report. */
  def warnings(options: Map[String, String]): Vector[String] = Vector.empty

  def session(options: Map[String, String], threads: Int): ProfilerSession

  /** In the coordinating process: a fork's output without what this profiler consumes, and its results for the
    * fork's whole measurement.
    */
  def forkOutput(options: Map[String, String], output: String): (String, Vector[ProfilerResult]) =
    (output, Vector.empty)

object Profilers:

  /** Created once: profilers may probe their tools. */
  private lazy val available: Vector[Profiler] = Platform.profilers

  /** Probed on first use: a fork only probes the profilers it runs. */
  private val reasons = scala.collection.mutable.Map.empty[String, Option[String]]

  private def unsupported(profiler: Profiler): Option[String] =
    reasons.getOrElseUpdate(profiler.name, profiler.unsupported)

  /** Splits `name:key=value;key=value`, as JMH's `-prof` does. */
  def parse(spec: String): (String, Map[String, String]) =
    val separator = spec.indexOf(':')
    val name = if separator < 0 then spec else spec.substring(0, separator)
    val text = if separator < 0 then "" else spec.substring(separator + 1)
    val options = text.split(";").toVector.filter(_.nonEmpty).map { entry =>
      val pair = entry.split("=", 2)
      pair(0) -> (if pair.length == 2 then pair(1) else "true")
    }
    require(name.nonEmpty, s"Invalid profiler: $spec")
    (name, options.toMap)

  def lookup(spec: String): (Profiler, Map[String, String]) =
    val (name, options) = parse(spec)
    val profiler = available
      .find(_.name == name)
      .getOrElse(
        throw new IllegalArgumentException(
          s"Unknown profiler: $name. Profilers on ${Platform.description}: " + available.map(_.name).mkString(", ")
        )
      )
    unsupported(profiler).foreach(reason =>
      throw new IllegalArgumentException(s"Profiler $name is not supported on ${Platform.description}: $reason")
    )
    val known = profiler.options.map(_._1).toSet
    options.keys.filterNot(known).foreach { key =>
      throw new IllegalArgumentException(
        s"Unknown option $key of profiler $name" +
          (if known.isEmpty then "; it takes no options" else "; options: " + known.toVector.sorted.mkString(", "))
      )
    }
    (profiler, options)

  /** Checks the selection before anything runs and prints what the platform cannot report. */
  def validate(specs: Vector[String]): Unit =
    specs.map(lookup).foreach { case (profiler, options) =>
      profiler.warnings(options).foreach(w => Console.err.println(s"# WARNING: profiler ${profiler.name}: $w"))
    }

  def sessions(specs: Vector[String], threads: Int): Vector[ProfilerSession] =
    specs.map(lookup).map { case (profiler, options) => profiler.session(options, threads) }

  /** Stops the sessions in reverse, so that each profiler measures within the others. */
  def iterationStop(sessions: Vector[ProfilerSession], allOperations: Long): Vector[ProfilerResult] =
    sessions.reverseIterator.flatMap(_.iterationStop(allOperations)).toVector

  /** Stops every session and adds what they report after the trial to the measured iterations. */
  def finish(
      sessions: Vector[ProfilerSession],
      warmupIterations: Int,
      measured: Vector[IterationResult]
  ): Vector[IterationResult] =
    if sessions.isEmpty then return measured
    val late = sessions.map(_.trialStop()).flatMap(_.toVector).groupMapReduce(_._1)(_._2)(_ ++ _)
    val byIteration = measured.zipWithIndex.map { case (result, index) =>
      late.get(warmupIterations + index).fold(result)(extra => result.copy(profiles = result.profiles ++ extra))
    }
    attachToLast(byIteration, late.getOrElse(ProfilerSession.Last, Vector.empty))

  /** Results that cover a fork's whole measurement go to its last measured iteration. */
  def attachToLast(measured: Vector[IterationResult], results: Vector[ProfilerResult]): Vector[IterationResult] =
    if results.isEmpty || measured.isEmpty then measured
    else measured.updated(measured.size - 1, measured.last.copy(profiles = measured.last.profiles ++ results))

  /** Lets the selected profilers read a fork's output in the coordinating process. */
  def forkOutput(specs: Vector[String], output: String): (String, Vector[ProfilerResult]) =
    specs.map(lookup).foldLeft((output, Vector.empty[ProfilerResult])) { case ((text, results), (profiler, options)) =>
      val (rest, extra) = profiler.forkOutput(options, text)
      (rest, results ++ extra)
    }

  def listing: String =
    val (missing, supported) = available.partition(p => unsupported(p).nonEmpty)
    val width = (available.map(_.name.length) :+ 1).max
    def describe(p: Profiler, text: String): String =
      val head = String.format(s"%${width + 2}s: %s", p.name, text)
      (head +: p.options.map { case (key, help) => " " * (width + 4) + s"$key: $help" }).mkString("\n")
    val sections =
      Vector("Supported profilers:\n" + supported.map(p => describe(p, p.description)).mkString("\n")) ++
        Option
          .when(missing.nonEmpty)(
            "Unsupported profilers:\n" + missing.map(p => describe(p, unsupported(p).get)).mkString("\n")
          )
          .toVector
    sections.mkString("", "\n\n", "\n")

  /** A JMH profiler that this platform cannot run, listed with the reason. */
  def unavailable(profilerName: String, reason: String): Profiler = new Profiler:
    def name: String = profilerName
    def description: String = reason
    override def unsupported: Option[String] = Some(reason)
    def session(options: Map[String, String], threads: Int): ProfilerSession =
      throw new UnsupportedOperationException(reason)

  def positiveOption(options: Map[String, String], key: String, default: Int): Int =
    options.get(key).fold(default) { value =>
      val number =
        value.toIntOption.getOrElse(throw new IllegalArgumentException(s"Option $key expects a number, not $value"))
      require(number > 0, s"Option $key must be positive, not $value")
      number
    }

  def booleanOption(options: Map[String, String], key: String, default: Boolean): Boolean =
    options.get(key).fold(default) { value =>
      require(value == "true" || value == "false", s"Option $key expects true or false, not $value")
      value == "true"
    }

end Profilers

/** `-prof gc`: allocation rates, collection count and time, as JMH's `GCProfiler`. */
final class GcProfiler(memory: GcProfiler.Memory) extends Profiler:
  def name: String = "gc"
  def description: String = memory.description

  override def options: Vector[(String, String)] =
    Vector("alloc" -> "report allocation rates, true by default")

  override def warnings(options: Map[String, String]): Vector[String] =
    val alloc = Profilers.booleanOption(options, "alloc", true)
    (if alloc then memory.allocationUnsupported.toVector ++ memory.warnings else Vector.empty) ++
      memory.collectionUnsupported.toVector

  def session(options: Map[String, String], threads: Int): ProfilerSession =
    memory.session(Profilers.booleanOption(options, "alloc", true) && memory.allocationUnsupported.isEmpty, threads)

object GcProfiler:

  /** What a platform can measure for [[GcProfiler]]. */
  trait Memory:
    def description: String

    /** Why allocated bytes cannot be measured, or `None` when they can. */
    def allocationUnsupported: Option[String] = None

    /** Why collections cannot be counted, or `None` when they can. */
    def collectionUnsupported: Option[String] = None

    /** Limits of the allocation measurement, printed once per run. */
    def warnings: Vector[String] = Vector.empty

    def session(alloc: Boolean, threads: Int): ProfilerSession

  /** Per-thread allocation counters and process-wide collection counters. */
  abstract class ThreadCounters extends Memory:
    /** Bytes allocated so far by the calling thread; only called when allocation is supported. */
    def threadAllocatedBytes(): Long

    /** Collections so far and their total time in milliseconds; only called when collections are supported. */
    def collections(): (Long, Long)

    def session(alloc: Boolean, threads: Int): ProfilerSession = new ThreadSession(this, alloc, threads)

  final class ThreadSession(memory: ThreadCounters, alloc: Boolean, threads: Int) extends ProfilerSession:
    private val collecting = memory.collectionUnsupported.isEmpty
    private val workerBefore = new Array[Long](threads)
    private val workerAllocated = new Array[Long](threads)
    private var coordinatorBefore = 0L
    private var startNanos = 0L
    private var countBefore = 0L
    private var timeBefore = 0L

    override def workerStart(worker: Int): Unit =
      if alloc then workerBefore(worker) = memory.threadAllocatedBytes()

    override def workerStop(worker: Int): Unit =
      if alloc then workerAllocated(worker) = memory.threadAllocatedBytes() - workerBefore(worker)

    override def iterationStart(measurement: Boolean): Unit =
      if collecting then
        val (count, time) = memory.collections()
        countBefore = count; timeBefore = time
      if alloc then
        Arrays.fill(workerAllocated, 0L)
        coordinatorBefore = memory.threadAllocatedBytes()
      startNanos = System.nanoTime()

    def iterationStop(allOperations: Long): Vector[ProfilerResult] =
      val elapsed = System.nanoTime() - startNanos
      val allocated =
        if alloc then
          var total = memory.threadAllocatedBytes() - coordinatorBefore
          var worker = 0
          while worker < threads do
            total += workerAllocated(worker)
            worker += 1
          total
        else 0L
      val (count, time) = if collecting then memory.collections() else (0L, 0L)
      results(
        alloc,
        collecting,
        allocated.toDouble,
        count - countBefore,
        (time - timeBefore).toDouble,
        allOperations,
        elapsed
      )

  end ThreadSession

  /** One iteration's results; like JMH, omits `gc.time` without collections and the norm without allocation. */
  def results(
      alloc: Boolean,
      collecting: Boolean,
      allocated: Double,
      count: Long,
      timeMillis: Double,
      allOperations: Long,
      elapsedNanos: Long
  ): Vector[ProfilerResult] =
    val results = Vector.newBuilder[ProfilerResult]
    if collecting then
      results += ProfilerResult("gc.count", count.toDouble, "counts", AggregationPolicy.SUM)
      if count != 0 || timeMillis != 0 then
        results += ProfilerResult("gc.time", timeMillis, "ms", AggregationPolicy.SUM)
    if alloc then
      results += ProfilerResult(
        "gc.alloc.rate",
        if elapsedNanos > 0 then allocated / 1024 / 1024 * 1e9 / elapsedNanos else Double.NaN,
        "MB/sec",
        AggregationPolicy.AVG
      )
      if allocated != 0 then
        results += ProfilerResult(
          "gc.alloc.rate.norm",
          if allOperations != 0 then allocated / allOperations else Double.NaN,
          "B/op",
          AggregationPolicy.AVG
        )
    results.result()

end GcProfiler

/** `-prof mempool`: the peak use of every memory pool during each iteration, as JMH's `MemPoolProfiler`. */
final class MemPoolProfiler(pools: MemPoolProfiler.Pools) extends Profiler:
  def name: String = "mempool"
  def description: String = pools.description
  override def unsupported: Option[String] = pools.unsupported

  def session(options: Map[String, String], threads: Int): ProfilerSession = new ProfilerSession:
    override def iterationStart(measurement: Boolean): Unit = pools.resetPeaks()
    def iterationStop(allOperations: Long): Vector[ProfilerResult] =
      MemPoolProfiler.results(pools.peaks(), pools.isCode)

object MemPoolProfiler:

  /** What a platform can measure for [[MemPoolProfiler]]. */
  trait Pools:
    def description: String
    def unsupported: Option[String] = None

    /** Restarts peak tracking. */
    def resetPeaks(): Unit

    /** Peak used bytes of every pool since [[resetPeaks]]. */
    def peaks(): Vector[(String, Double)]

    /** Pools of compiled code, also reported together as `mempool.total.codeheap.used`. */
    def isCode(pool: String): Boolean

  /** JMH's results, in KiB: every pool, the code pools and the total. */
  def results(peaks: Vector[(String, Double)], isCode: String => Boolean): Vector[ProfilerResult] =
    def kib(label: String, bytes: Double) = ProfilerResult(label, bytes / 1024, "KiB", AggregationPolicy.MAX)
    val code = peaks.collect { case (pool, bytes) if isCode(pool) => bytes }
    peaks.map((pool, bytes) => kib(s"mempool.$pool.used", bytes)) ++
      Option.when(code.nonEmpty)(kib("mempool.total.codeheap.used", code.sum)) :+
      kib("mempool.total.used", peaks.map(_._2).sum)
