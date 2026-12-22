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

import org.openjdk.jmh.results.AggregationPolicy

/** `-prof comp`, as JMH's `CompilerProfiler`: JIT compilation time during each iteration, and in total. */
object CompilerProfiler extends Profiler:
  def name: String = "comp"
  def description: String = "JIT compiler profiling via standard MBeans"

  private lazy val bean = Option(ManagementFactory.getCompilationMXBean())

  override def unsupported: Option[String] = bean match
    case None                                                     => Some("this JVM has no JIT compiler MXBean")
    case Some(bean) if !bean.isCompilationTimeMonitoringSupported => Some("compilation time monitoring is disabled")
    case _                                                        => None

  def session(options: Map[String, String], threads: Int): ProfilerSession = new ProfilerSession:
    private var before = 0L
    override def iterationStart(measurement: Boolean): Unit = before = bean.get.getTotalCompilationTime
    def iterationStop(allOperations: Long): Vector[ProfilerResult] =
      val total = bean.get.getTotalCompilationTime
      Vector(
        ProfilerResult("compiler.time.profiled", (total - before).toDouble, "ms", AggregationPolicy.SUM),
        ProfilerResult("compiler.time.total", total.toDouble, "ms", AggregationPolicy.MAX)
      )
