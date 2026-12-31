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

import java.nio.file.{Files, Path}

import org.openjdk.jmh.results.AggregationPolicy

/** `-prof perfnorm`, as JMH's: counters of the benchmark process during the measurement, from Linux's `perf stat`,
  * normalized per operation. One observation per fork, attached to its last measurement iteration.
  */
object PerfNormProfiler extends Profiler:
  def name: String = "perfnorm"
  def description: String = "Linux perf statistics, normalized by operation count"

  override lazy val unsupported: Option[String] =
    if Samplers.isMac then Some("hardware counters on macOS need xctrace (Xcode) or kperf, which SMH does not use")
    else Samplers.perfMissing.orElse(permissionMissing)

  /** `perf stat` refuses to count, as with a high `kernel.perf_event_paranoid`. */
  private def permissionMissing: Option[String] =
    val (status, output) = Samplers.run("perf", "stat", "-x", ",", "-e", "task-clock", "--", "true")
    Option.when(status != 0)("perf stat cannot count events:\n" + output.trim)

  override def options: Vector[(String, String)] = Vector(
    "events" -> s"comma-separated perf events, by default ${defaultEvents.mkString(",")}"
  )

  def session(options: Map[String, String], threads: Int): ProfilerSession =
    val events = options.get("events").fold(defaultEvents)(_.split(",").toVector.filter(_.nonEmpty))
    require(events.nonEmpty, "Option events needs at least one event")
    new Samplers.Session(Samplers.Attach.Silent):
      protected def command(pid: Long, output: Path): Vector[String] =
        Vector("perf", "stat", "-x", ",", "-e", events.mkString(","), "-p", pid.toString, "-o", output.toString)
      protected def report(output: Path, operations: Long): Vector[ProfilerResult] =
        normalize(parse(Files.readString(output)), operations)

  /** JMH's default events. */
  val defaultEvents: Vector[String] = Vector(
    "cycles",
    "instructions",
    "branches",
    "branch-misses",
    "L1-dcache-loads",
    "L1-dcache-load-misses",
    "L1-icache-load-misses",
    "dTLB-loads",
    "dTLB-load-misses",
    "iTLB-load-misses"
  )

  /** `perf stat -x,` lines: value, unit, event, ...; events that were not counted are left out. Values of an event
    * split over several lines, as with hybrid CPUs, are summed.
    */
  def parse(text: String): Vector[(String, Double)] =
    text.linesIterator
      .filterNot(line => line.trim.isEmpty || line.startsWith("#"))
      .flatMap { line =>
        val fields = line.split(",", -1)
        if fields.length < 3 then None
        else fields(0).toDoubleOption.map(value => fields(2) -> value)
      }
      .toVector
      .groupMapReduce(_._1)(_._2)(_ + _)
      .toVector

  /** Per-operation results, with JMH's derived CPI and IPC; events counted in user mode only end in `:u`. */
  def normalize(counts: Vector[(String, Double)], operations: Long): Vector[ProfilerResult] =
    val byEvent = counts.toMap
    def count(event: String) = byEvent.get(event).orElse(byEvent.get(event + ":u"))
    val perOperation = counts.sortBy(_._1).map { (event, value) =>
      ProfilerResult(event, value / operations, "#/op", AggregationPolicy.AVG)
    }
    val ratios =
      for
        cycles <- count("cycles")
        instructions <- count("instructions")
        if cycles > 0 && instructions > 0
      yield Vector(
        ProfilerResult("CPI", cycles / instructions, "clks/insn", AggregationPolicy.AVG),
        ProfilerResult("IPC", instructions / cycles, "insns/clk", AggregationPolicy.AVG)
      )
    perOperation ++ ratios.toVector.flatten

end PerfNormProfiler
