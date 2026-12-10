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

import org.openjdk.jmh.results.AggregationPolicy

/** `-prof comp` on Node.js: V8 traces its optimizing compilations and deoptimizations during measurement iterations.
  * V8 prints the traces on the fork's output, where the coordinating process counts and removes them.
  */
final class V8CompilerProfiler(isWasm: Boolean) extends Profiler:
  def name: String = "comp"
  def description: String = "V8 optimizing compilations and deoptimizations, from --trace-opt and --trace-deopt"

  override def unsupported: Option[String] =
    Option.when(isWasm)("V8 does not trace WebAssembly tier-up as it does JavaScript compilations")

  override def warnings(options: Map[String, String]): Vector[String] =
    Vector("results need forks: in-process runs (-f 0) print V8's traces instead")

  def session(options: Map[String, String], threads: Int): ProfilerSession = new ProfilerSession:
    private var tracing = false
    private def trace(enabled: Boolean): Unit =
      if enabled != tracing then
        Host.v8Flags(if enabled then "--trace-opt --trace-deopt" else "--no-trace-opt --no-trace-deopt")
        tracing = enabled
    override def iterationStart(measurement: Boolean): Unit = trace(measurement)
    def iterationStop(allOperations: Long): Vector[ProfilerResult] = Vector.empty
    override def trialStop(): Map[Int, Vector[ProfilerResult]] =
      trace(false)
      Map.empty

  override def forkOutput(options: Map[String, String], output: String): (String, Vector[ProfilerResult]) =
    V8CompilerProfiler.extract(output)

object V8CompilerProfiler:
  private val Compiled = raw"\[completed compiling .* - took ([0-9.]+), ([0-9.]+), ([0-9.]+) ms\]".r.unanchored

  private val tracePrefixes = Vector(
    "[marking ",
    "[not marking ",
    "[compiling method ",
    "[completed ",
    "[aborted optimizing ",
    "[found optimized code ",
    "[optimizing ",
    "[bailout ",
    "[deoptimiz"
  )

  /** The output without trace lines, and the compilations, their time and the deoptimizations they trace. */
  def extract(output: String): (String, Vector[ProfilerResult]) =
    val (traces, rest) = output.linesWithSeparators.toVector.partition(line => tracePrefixes.exists(line.startsWith))
    var compilations = 0
    var millis = 0.0
    var deopts = 0
    traces.foreach { line =>
      line.stripLineEnd match
        case Compiled(prepare, execute, finalize) =>
          compilations += 1
          millis += prepare.toDouble + execute.toDouble + finalize.toDouble
        // Preparing for on-stack replacement is a tier-up, not a deoptimization.
        case trace if trace.startsWith("[bailout ") && !trace.contains("on stack replacement") => deopts += 1
        case _                                                                                 => ()
    }
    val results = Vector(
      ProfilerResult("compiler.time.profiled", millis, "ms", AggregationPolicy.SUM),
      ProfilerResult("compiler.compilations", compilations.toDouble, "#", AggregationPolicy.SUM),
      ProfilerResult("compiler.deopts", deopts.toDouble, "#", AggregationPolicy.SUM)
    )
    (rest.mkString, results)

end V8CompilerProfiler
