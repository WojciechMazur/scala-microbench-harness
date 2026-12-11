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

import java.nio.file.{Files, Path, Paths}

import org.openjdk.jmh.results.AggregationPolicy

/** `-prof stack` on Scala Native, which cannot read the stacks of its own threads: the operating system's sampler
  * samples the whole process, `sample` on macOS and `perf record` on Linux.
  *
  * Samples cover every thread, so frames where threads wait, such as the harness coordinator, are reported under
  * the WAITING state. The report is one profile of the whole trial, attached to its last iteration: the sampler
  * starts with the first iteration, warmup included, as `sample` takes up to seconds to attach after it reports
  * that it samples, and ahead-of-time compiled code is the same in warmup and measurement.
  */
object OsStackProfiler extends Profiler:
  def name: String = "stack"
  def description: String = "Stack profiler with the operating system's sampler: sample on macOS, perf on Linux"

  override def unsupported: Option[String] = backend.left.toOption

  override def options: Vector[(String, String)] = Vector(
    "period" -> "sampling period, milliseconds, 1 by default"
  )

  def session(options: Map[String, String], threads: Int): ProfilerSession =
    val period = Profilers.positiveOption(options, "period", 1)
    val sampler = backend.toOption.get
    new Samplers.Session(sampler.announces, sampler.settleMillis, fromFirstIteration = true):
      protected def command(pid: Long, output: Path): Vector[String] = sampler.command(pid, period, output)
      protected def report(output: Path, operations: Long): Vector[ProfilerResult] =
        sampler.report(output).map { case (frame, count) =>
          ProfilerResult("stack", count, "samples", AggregationPolicy.SUM, state(frame) + "\n" + named(frame))
        }

  /** Top frames of waiting threads, by symbol. */
  private val waiting = Set(
    "__psynch_cvwait",
    "__semwait_signal",
    "__ulock_wait",
    "__ulock_wait2",
    "__workq_kernreturn",
    "__psynch_mutexwait",
    "mach_msg2_trap",
    "mach_msg_trap",
    "kevent",
    "kevent_id",
    "__select",
    "read",
    "__read_nocancel",
    "__wait4",
    "nanosleep",
    "__nanosleep",
    "futex_wait",
    "do_futex_wait",
    "__futex_abstimed_wait_common",
    "syscall",
    "epoll_wait",
    "poll"
  )

  def state(symbol: String): String =
    if waiting(symbol.takeWhile(c => c != ' ' && c != '(')) then "WAITING" else "RUNNABLE"

  /** A frame with its Scala Native symbol decoded: `symbol (image)`. */
  private def named(frame: String): String =
    val split = frame.indexOf(' ')
    if split < 0 then Samplers.demangle(frame)
    else Samplers.demangle(frame.substring(0, split)) + frame.substring(split)

  sealed trait Backend:
    def announces: Boolean
    def settleMillis: Long = 0
    def command(pid: Long, periodMillis: Int, output: Path): Vector[String]
    def report(output: Path): Vector[(String, Double)]

  /** macOS `sample`: its "Sort by top of stack" summary, which lists frames sampled at least five times. */
  object MacSample extends Backend:
    def announces: Boolean = true
    override def settleMillis: Long = 1500

    def command(pid: Long, periodMillis: Int, output: Path): Vector[String] =
      Vector("/usr/bin/sample", pid.toString, "3600", periodMillis.toString, "-mayDie", "-file", output.toString)

    def report(output: Path): Vector[(String, Double)] = parseSample(Files.readString(output))

  /** Linux `perf record`, reported with `perf report`. */
  object LinuxPerf extends Backend:
    def announces: Boolean = false

    def command(pid: Long, periodMillis: Int, output: Path): Vector[String] =
      Vector(
        "perf",
        "record",
        "-F",
        math.max(1, 1000 / periodMillis).toString,
        "-p",
        pid.toString,
        "-o",
        output.toString
      )

    def report(output: Path): Vector[(String, Double)] =
      val (status, text) = Samplers.run(
        "perf",
        "report",
        "-i",
        output.toString,
        "--stdio",
        "--no-children",
        "--sort",
        "symbol",
        "--percent-limit",
        "0.1",
        "-F",
        "sample,symbol"
      )
      require(status == 0, "perf report failed:\n" + text)
      parsePerfReport(text)

  end LinuxPerf

  /** Lines such as `        sin  (in libsystem_m.dylib)        301`. */
  def parseSample(text: String): Vector[(String, Double)] =
    val Entry = raw"\s+(.+?)\s+\(in ([^)]+)\)\s+(?:load address .*?)?(\d+)\s*".r
    text.linesIterator
      .dropWhile(!_.startsWith("Sort by top of stack"))
      .drop(1)
      .takeWhile(_.trim.nonEmpty)
      .collect { case Entry(symbol, image, count) => s"$symbol ($image)" -> count.toDouble }
      .toVector

  /** Lines such as `      1234  [.] symbol`, without comments. */
  def parsePerfReport(text: String): Vector[(String, Double)] =
    val Entry = raw"\s*(\d+)\s+\[[^\]]*\]\s+(.+?)\s*".r
    text.linesIterator
      .filterNot(_.trim.startsWith("#"))
      .collect { case Entry(count, symbol) => symbol -> count.toDouble }
      .toVector

  lazy val backend: Either[String, Backend] =
    if Samplers.isMac then
      if Files.isExecutable(Paths.get("/usr/bin/sample")) then Right(MacSample)
      else Left("needs /usr/bin/sample, part of macOS")
    else if Samplers.isLinux then Samplers.perfMissing.toLeft(LinuxPerf)
    else Left("no sampler on " + System.getProperty("os.name", "this system"))

end OsStackProfiler
