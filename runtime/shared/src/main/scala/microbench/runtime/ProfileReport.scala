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

/** Text profiles, such as `-prof stack`, in JMH's `StackProfiler` layout. Each detail is a group, such as a thread
  * state, followed by its frames, one per line.
  */
object ProfileReport:
  val top = 10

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

  def renderAll(results: Vector[RunResult]): String =
    results.flatMap { run =>
      val name = run.descriptor.name + run.parameters.toVector.sorted.map((k, v) => s" [$k=$v]").mkString
      run.profileDetails.map((label, details) => render(name, label, details))
    }.mkString("\n")

end ProfileReport
