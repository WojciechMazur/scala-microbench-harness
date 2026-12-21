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

import java.lang.management.ManagementFactory
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicReferenceArray
import java.util.concurrent.locks.LockSupport

import scala.collection.mutable

import org.openjdk.jmh.results.AggregationPolicy

/** `-prof stack`, as JMH's `StackProfiler`: samples the stacks of the benchmark threads periodically and reports the
  * most frequent top frames per thread state.
  */
object StackProfiler extends Profiler:
  def name: String = "stack"
  def description: String = "Simple and naive Java stack profiler"

  override def options: Vector[(String, String)] = Vector(
    "lines" -> "frames per stack, 1 by default",
    "period" -> "sampling period, milliseconds, 10 by default"
  )

  def session(options: Map[String, String], threads: Int): ProfilerSession = new Session(
    threads,
    Profilers.positiveOption(options, "lines", 1),
    TimeUnit.MILLISECONDS.toNanos(Profilers.positiveOption(options, "period", 10))
  )

  final class Session(threads: Int, lines: Int, period: Long) extends BackgroundThreadSession("microbench-stack"):
    private val workers = new AtomicReferenceArray[Thread](threads)
    private lazy val bean = ManagementFactory.getThreadMXBean()
    private var ids = Array.emptyLongArray
    // Written by the sampler only; read after it stops.
    private val samples = mutable.HashMap.empty[String, Long]

    override def workerStart(worker: Int): Unit = workers.set(worker, Thread.currentThread())

    protected def reset(): Unit = samples.clear()

    /** One VM operation reads the stacks of every registered worker. */
    protected def step(): Unit =
      // Workers register when they start their first iteration.
      if ids.length < threads then ids = (0 until threads).flatMap(i => Option(workers.get(i))).map(_.getId).toArray
      if ids.nonEmpty then
        bean.getThreadInfo(ids, lines).foreach { info =>
          if info != null then
            val frames = info.getStackTrace.map(frame => frame.getClassName + "." + frame.getMethodName)
            val key = (info.getThreadState.toString +: frames).mkString("\n")
            samples(key) = samples.getOrElse(key, 0L) + 1
        }
      LockSupport.parkNanos(period)

    protected def results(allOperations: Long): Vector[ProfilerResult] =
      samples.toVector.map((key, count) =>
        ProfilerResult("stack", count.toDouble, "samples", AggregationPolicy.SUM, key)
      )

end StackProfiler
