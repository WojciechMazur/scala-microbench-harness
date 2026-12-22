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
    out ++= "....[Thread state distributions]" + "." * 60 + "\n"
    byState.foreach((state, _, count) => out ++= s"${percent(count, total)}         $state\n")
    byState.foreach { (state, entries, stateTotal) =>
      out ++= s"\n....[Thread state: $state]" + "." * 60 + "\n"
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

  /** `perfasm`: details are the function, the instruction's offset in it and the instruction, or offset -1 for a
    * whole function outside the hottest ones.
    */
  def renderAssembly(benchmark: String, details: Vector[(String, Double)]): String =
    final case class Line(symbol: String, offset: Long, text: String, samples: Double)
    val lines = details.map { case (detail, samples) =>
      val parts = detail.split("\n", 3)
      Line(parts(0), parts(1).toLong, if parts.length > 2 then parts(2) else "", samples)
    }
    val total = lines.map(_.samples).sum
    def percent(value: Double): String = if value == 0 then "       " else f"${100 * value / total}%6.2f%%"
    val functions = lines.groupMapReduce(_.symbol)(_.samples)(_ + _).toVector.sortBy(-_._2)
    val annotated = lines.filter(_.offset >= 0).groupBy(_.symbol)
    val out = new StringBuilder
    out ++= s"Secondary result \"$benchmark:asm\":\n"
    out ++= f"$total%.0f samples\n"
    functions.filter((symbol, _) => annotated.contains(symbol)).zipWithIndex.foreach {
      case ((symbol, samples), index) =>
        out ++= s"\n....[Hottest region ${index + 1}]" + "." * 60 + "\n"
        out ++= s"${percent(samples)} $symbol\n\n"
        annotated(symbol).sortBy(_.offset).foreach { l =>
          out ++= f"${percent(l.samples)}  +0x${l.offset}%04x: ${l.text}\n"
        }
    }
    out ++= "\n....[Hottest functions]" + "." * 60 + "\n"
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
