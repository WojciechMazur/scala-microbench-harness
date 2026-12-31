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

/** Text profiles: `-prof stack` in JMH's `StackProfiler` layout, where each detail is a thread state followed by
  * its frames, one per line, and `-prof perfasm` as annotated hottest regions.
  */
object ProfileReport:
  val top = 10

  /** The label of `perfasm` profiles, rendered as annotated disassembly rather than as stacks. */
  val AssemblyLabel = "asm"

  /** A detail of `perfasm`: an instruction and its offset in the function, or a whole function outside the hottest
    * ones.
    */
  final case class AssemblyLine(function: String, instruction: Option[(Long, String)]):
    def encode: String = function + instruction.fold("")((offset, text) => s"\n$offset\n$text")

  object AssemblyLine:

    def decode(detail: String): AssemblyLine = detail.split("\n", 3) match
      case Array(function, offset, text) => AssemblyLine(function, Some(offset.toLong -> text))
      case _                             => AssemblyLine(detail, None)

  private def section(title: String): String = s"....[$title]" + "." * 60 + "\n"

  def render(benchmark: String, label: String, details: Vector[(String, Double)]): String =
    val total = details.map(_._2).sum
    def percent(value: Double, of: Double): String = f"${100 * value / of}%5.1f%%"
    val byState = details
      .groupBy(_._1.takeWhile(_ != '\n'))
      .toVector
      .map((state, entries) => (state, entries, entries.map(_._2).sum))
      .sortBy(-_._3)
    val out = new StringBuilder
    out ++= s"Secondary result \"$benchmark:$label\":\n"
    out ++= f"$total%.0f samples, ${details.size} distinct entries; top $top per thread state\n\n"
    out ++= section("Thread state distributions")
    byState.foreach((state, _, count) => out ++= s"${percent(count, total)}         $state\n")
    byState.foreach { (state, entries, stateTotal) =>
      out ++= "\n" + section(s"Thread state: $state")
      entries.take(top).foreach { (detail, count) =>
        val frames = detail.split('\n').drop(1)
        out ++=
          s"${percent(count, total)} ${percent(count, stateTotal)} ${frames.headOption.getOrElse("<no frames>")}\n"
        frames.drop(1).foreach(frame => out ++= " " * 15 + frame + "\n")
      }
      if entries.size > top then
        val rest = entries.drop(top).map(_._2).sum
        out ++= s"${percent(rest, total)} ${percent(rest, stateTotal)} <other>\n"
    }
    out.result()

  /** `perfasm`: details are encoded [[AssemblyLine]]s. */
  def renderAssembly(benchmark: String, details: Vector[(String, Double)]): String =
    val lines = details.map((detail, samples) => (AssemblyLine.decode(detail), samples))
    val total = lines.map(_._2).sum
    def percent(value: Double): String = if value == 0 then "       " else f"${100 * value / total}%6.2f%%"
    val functions = lines.groupMapReduce(_._1.function)(_._2)(_ + _).toVector.sortBy(-_._2)
    val annotated = lines
      .collect { case (AssemblyLine(function, Some((offset, text))), samples) => (function, offset, text, samples) }
      .groupBy(_._1)
    val out = new StringBuilder
    out ++= s"Secondary result \"$benchmark:$AssemblyLabel\":\n"
    out ++= f"$total%.0f samples\n"
    functions.filter((symbol, _) => annotated.contains(symbol)).zipWithIndex.foreach {
      case ((symbol, samples), index) =>
        out ++= "\n" + section(s"Hottest region ${index + 1}")
        out ++= s"${percent(samples)} $symbol\n\n"
        annotated(symbol).sortBy(_._2).foreach { (_, offset, text, samples) =>
          out ++= f"${percent(samples)}  +0x$offset%04x: $text\n"
        }
    }
    out ++= "\n" + section("Hottest functions")
    functions.take(20).foreach { case (symbol, samples) => out ++= s"${percent(samples)}  $symbol\n" }
    out.result()

  def renderAll(results: Vector[RunResult]): String =
    results.flatMap { run =>
      val name = run.descriptor.name + run.parameters.toVector.sorted.map((k, v) => s" [$k=$v]").mkString
      run.profileDetails.map { (label, details) =>
        if label == AssemblyLabel then renderAssembly(name, details) else render(name, label, details)
      }
    }.mkString("\n")

end ProfileReport
