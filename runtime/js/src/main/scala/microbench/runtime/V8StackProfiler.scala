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

import scala.scalajs.js

import org.openjdk.jmh.results.AggregationPolicy

/** `-prof stack` on Node.js: V8's sampling CPU profiler samples the benchmark's own thread, so every sample is
  * RUNNABLE. It runs for the whole trial, as V8 attributes samples in inlined functions only in code optimized while
  * it profiles; samples are counted by the iteration they fall in.
  */
final class V8StackProfiler(isWasm: Boolean) extends Profiler:
  def name: String = "stack"
  def description: String = "Stack profiler with V8's sampling CPU profiler"

  override def unsupported: Option[String] = Option.when(isWasm)(
    "V8 attributes WebAssembly samples to unnamed functions, with inlined callees merged into their callers"
  )

  override def options: Vector[(String, String)] = Vector(
    "lines" -> "frames per stack, 1 by default",
    "period" -> "sampling period, microseconds, 1000 by default"
  )

  def session(options: Map[String, String], threads: Int): ProfilerSession =
    val lines = Profilers.positiveOption(options, "lines", 1)
    val period = Profilers.positiveOption(options, "period", 1000)
    new ProfilerSession:
      // Iteration boundaries on the profiler's clock: start and end of each iteration.
      private val intervals = js.Array[Double]()

      override def iterationStart(measurement: Boolean): Unit =
        if intervals.length == 0 then Host.cpuProfileStart(period)
        intervals.push(Host.cpuProfileClock())

      def iterationStop(allOperations: Long): Vector[ProfilerResult] =
        intervals.push(Host.cpuProfileClock())
        Vector.empty

      override def trialStop(): Map[Int, Vector[ProfilerResult]] =
        if intervals.length == 0 then return Map.empty
        // A failed iteration has a start and no end.
        if intervals.length % 2 == 1 then intervals.push(Host.cpuProfileClock())
        Host
          .cpuProfileStop(lines, intervals)
          .toVector
          .grouped(3)
          .toVector
          .map { triple =>
            val iteration = triple(0).asInstanceOf[Double].toInt
            val stack = triple(1).asInstanceOf[String]
            iteration ->
              ProfilerResult("stack", triple(2).asInstanceOf[Double], "samples", AggregationPolicy.SUM, stack)
          }
          .groupMap(_._1)(_._2)

  end session

end V8StackProfiler
