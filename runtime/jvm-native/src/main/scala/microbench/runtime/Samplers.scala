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

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import java.util.concurrent.TimeUnit

/** Running an external sampler, such as `sample` or `perf`, against the benchmark process. */
object Samplers:
  val isMac: Boolean = scala.util.Properties.isMac
  val isLinux: Boolean = scala.util.Properties.isLinux

  def onPath(executable: String): Boolean =
    sys.env.getOrElse("PATH", "").split(java.io.File.pathSeparatorChar).exists { directory =>
      Files.isExecutable(Paths.get(directory, executable))
    }

  /** Why Linux `perf` cannot run, or `None` when it can. */
  lazy val perfMissing: Option[String] =
    if !isLinux then Some("perf is the Linux backend")
    else Option.unless(onPath("perf"))("needs perf on the PATH: install linux-tools (Debian, Ubuntu) or perf (Fedora)")

  /** `perf record` of a process at a frequency, in hertz, into a file. */
  def perfRecord(pid: Long, frequency: Int, output: Path): Vector[String] =
    Vector("perf", "record", "-F", frequency.toString, "-p", pid.toString, "-o", output.toString)

  /** Runs a command to completion: its exit status and its output, standard error included. */
  def run(command: String*): (Int, String) =
    val process = new ProcessBuilder(command*).redirectErrorStream(true).start()
    val output = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
    (process.waitFor(), output)

  /** Scala Native method symbols, `_SM<length><owner>D<length><method>...`, as `owner.method`; others unchanged. */
  def demangle(symbol: String): String =
    def segment(at: Int): Option[(String, Int)] =
      val digits = symbol.drop(at).takeWhile(_.isDigit)
      if digits.isEmpty then None
      else
        val start = at + digits.length
        val end = start + digits.toInt
        Option.when(end <= symbol.length)(symbol.substring(start, end) -> end)
    if !symbol.startsWith("_SM") then symbol
    else
      segment(3).fold(symbol) { case (owner, next) =>
        if next < symbol.length && symbol(next) == 'D' then
          segment(next + 1).fold(owner) { case (m, _) => s"$owner.$m" }
        else owner
      }

  /** Interrupts a sampler until it exits, as it can miss a signal while it attaches; it then writes its report.
    * Gives up after two minutes, which covers writing a large report.
    */
  def stop(process: Process): Unit =
    val deadline = System.nanoTime() + TimeUnit.MINUTES.toNanos(2)
    while process.isAlive && System.nanoTime() < deadline do
      // SIGINT makes the sampler write its report; it may have exited in between.
      run("kill", "-INT", process.pid().toString)
      process.waitFor(5, TimeUnit.SECONDS)
    if process.isAlive then
      process.destroyForcibly()
      throw new IllegalStateException(s"The sampler ${process.pid()} did not stop within two minutes")

  /** How a sampler shows that it is attached. */
  enum Attach:
    /** It prints a line. */
    case Prints

    /** It writes to its report file. */
    case Writes

    /** It shows nothing: it gets 200 ms. */
    case Silent

  /** An external sampler of this process from the first measurement iteration, or from the very first iteration
    * for samplers too slow to attach, to the end of the trial. Its report covers the measurement as a whole: one
    * observation per fork, on the last measurement iteration.
    *
    * @param settleMillis
    *   how long the sampler takes to sample after it shows that it is attached
    */
  abstract class Session(attach: Attach, settleMillis: Long = 0, fromFirstIteration: Boolean = false)
      extends ProfilerSession:
    private var process: Process = null
    private var output: Path = null
    private var measuring = false
    private var measuredOperations = 0L

    /** The sampler's command, which writes its report to `output`. */
    protected def command(pid: Long, output: Path): Vector[String]

    /** Results from the sampler's report and the operations of the measurement. */
    protected def report(output: Path, operations: Long): Vector[ProfilerResult]

    override def iterationStart(measurement: Boolean): Unit =
      measuring = measurement
      if process == null && (measurement || fromFirstIteration) then start()

    private def start(): Unit =
      output = Files.createTempFile("microbench-sampler", ".txt")
      val arguments = command(Platform.processId, output)
      process = new ProcessBuilder(arguments*).redirectErrorStream(true).start()
      val reader = new java.io.BufferedReader(new java.io.InputStreamReader(process.getInputStream))
      def stopped = s"${arguments.head} stopped before sampling: exit ${process.waitFor()}"
      // Wait until the sampler is attached, so that the measurement is sampled from its start.
      attach match
        case Attach.Prints => require(reader.readLine() != null, stopped)
        case Attach.Writes =>
          val deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(30)
          while Files.size(output) == 0 && process.isAlive && System.nanoTime() < deadline do Thread.sleep(10)
          require(process.isAlive, stopped)
          if Files.size(output) == 0 then
            stop(process)
            throw new IllegalStateException(s"${arguments.head} did not start sampling within 30 seconds")
        case Attach.Silent =>
          Thread.sleep(200)
          require(process.isAlive, stopped)
      Thread.sleep(settleMillis)
      val drain = new Thread(() => while reader.readLine() != null do (), "microbench-sampler-output")
      drain.setDaemon(true)
      drain.start()

    def iterationStop(allOperations: Long): Vector[ProfilerResult] =
      if measuring then measuredOperations += allOperations
      Vector.empty

    override def trialStop(): Map[Int, Vector[ProfilerResult]] =
      if process == null then return Map.empty
      try
        stop(process)
        if measuredOperations == 0 then Map.empty
        else Map(ProfilerSession.Last -> report(output, measuredOperations))
      finally
        Files.deleteIfExists(output)
        process = null

  end Session

end Samplers
