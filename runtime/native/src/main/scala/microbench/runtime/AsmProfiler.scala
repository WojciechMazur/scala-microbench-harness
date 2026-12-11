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

/** `-prof perfasm` on Scala Native: samples program counters of the benchmark process during the measurement, then
  * annotates the disassembly of the hottest functions of its executable, as JMH's `perfasm` and `dtraceasm` do with
  * the JIT's assembly.
  *
  * Backends: `dtrace` on macOS, which needs root, and `perf` on Linux. `objdump` disassembles the executable.
  */
final class AsmProfiler(executable: => String) extends Profiler:
  import AsmProfiler.*

  def name: String = "perfasm"
  def description: String = "Assembly profiler: hottest native code, annotated with sampled program counters"

  override def unsupported: Option[String] = Backend.default.left.toOption

  override def options: Vector[(String, String)] = Vector(
    "backend" -> s"sampler: ${Backend.all.map(_.name).mkString(", ")}; the platform's own by default",
    "top" -> "hottest functions to annotate, 5 by default",
    "frequency" -> "samples per second, 997 by default"
  )

  def session(options: Map[String, String], threads: Int): ProfilerSession =
    val backend = options.get("backend") match
      case None       => Backend.default.toOption.get
      case Some(name) =>
        Backend.all.find(_.name == name).getOrElse(
          throw new IllegalArgumentException(
            s"Unknown perfasm backend $name; backends: ${Backend.all.map(_.name).mkString(", ")}"
          )
        )
    backend.missing.foreach(reason => throw new IllegalArgumentException(s"perfasm backend ${backend.name}: $reason"))
    val top = Profilers.positiveOption(options, "top", 5)
    val frequency = Profilers.positiveOption(options, "frequency", 997)
    val binary = executable
    new Samplers.Session(backend.announces):
      protected def command(pid: Long, output: Path): Vector[String] = backend.command(pid, frequency, output)
      protected def report(output: Path, operations: Long): Vector[ProfilerResult] =
        annotate(backend.samples(output, binary), top, binary)

end AsmProfiler

object AsmProfiler:

  /** Samples per function symbol and offset into it. */
  final case class Pc(symbol: String, offset: Long)

  final case class Instruction(offset: Long, text: String)

  sealed trait Backend:
    def name: String

    /** What is missing to run, or `None`. */
    def missing: Option[String]

    /** Whether the sampler prints a line once it samples. */
    def announces: Boolean

    def command(pid: Long, frequency: Int, output: Path): Vector[String]
    def samples(output: Path, executable: String): Vector[(Pc, Long)]

  object Backend:
    val all: Vector[Backend] = Vector(DTrace, Perf)

    lazy val default: Either[String, Backend] =
      if Samplers.isMac then DTrace.missing.toLeft(DTrace)
      else if Samplers.isLinux then Perf.missing.toLeft(Perf)
      else Left("no backend on " + System.getProperty("os.name", "this system"))

  /** Whether this process runs as root. */
  private lazy val root: Boolean = Samplers.run("id", "-u")._2.trim == "0"

  /** macOS: DTrace's profile provider, symbolized by DTrace itself as `image`symbol+offset`. As with JMH's
    * `dtraceasm`, it needs root: run the benchmark with sudo, or allow `sudo -n /usr/sbin/dtrace`.
    */
  object DTrace extends Backend:
    def name: String = "dtrace"
    def announces: Boolean = true

    lazy val missing: Option[String] =
      if !Samplers.isMac then Some("DTrace is the macOS backend")
      else if !Files.isExecutable(Paths.get("/usr/sbin/dtrace")) then Some("needs /usr/sbin/dtrace")
      else if !root && Samplers.run("sudo", "-n", "/usr/sbin/dtrace", "-V")._1 != 0 then
        Some("DTrace needs root: run the benchmark with sudo, or allow passwordless sudo for /usr/sbin/dtrace")
      else None

    def command(pid: Long, frequency: Int, output: Path): Vector[String] =
      val script =
        s"""BEGIN { printf("sampling\\n"); } profile-$frequency /pid == $pid && arg1 != 0/ { @pc[uaddr(arg1)] = count(); }"""
      (if root then Vector.empty else Vector("sudo", "-n")) ++
        Vector("/usr/sbin/dtrace", "-q", "-x", "aggsize=16m", "-o", output.toString, "-n", script)

    def samples(output: Path, executable: String): Vector[(Pc, Long)] =
      parseDTrace(Files.readString(output), Paths.get(executable).getFileName.toString)

  /** Linux: `perf record` of cycles, read back with `perf script`. */
  object Perf extends Backend:
    def name: String = "perf"
    def announces: Boolean = false
    def missing: Option[String] = Samplers.perfMissing

    def command(pid: Long, frequency: Int, output: Path): Vector[String] =
      Vector("perf", "record", "-F", frequency.toString, "-p", pid.toString, "-o", output.toString)

    def samples(output: Path, executable: String): Vector[(Pc, Long)] =
      val (status, text) = Samplers.run("perf", "script", "-i", output.toString, "-F", "ip,sym,symoff,dso")
      require(status == 0, "perf script failed:\n" + text)
      parsePerfScript(text, executable)

  /** DTrace aggregation lines such as `  bench`_SM...hotSpotidEO+0x2c      57`, for the executable's own image. */
  def parseDTrace(text: String, image: String): Vector[(Pc, Long)] =
    val Entry = raw"\s*([^`\s]+)`(.+?)\+0x([0-9a-f]+)\s+(\d+)\s*".r
    val Start = raw"\s*([^`\s]+)`(\S+?)\s+(\d+)\s*".r
    text.linesIterator.collect {
      case Entry(`image`, symbol, offset, count) => Pc(symbol, java.lang.Long.parseLong(offset, 16)) -> count.toLong
      case Start(`image`, symbol, count)         => Pc(symbol, 0L) -> count.toLong
    }.toVector.groupMapReduce(_._1)(_._2)(_ + _).toVector

  /** `perf script -F ip,sym,symoff,dso` lines such as `  55d0c0de0888 _SM...hotSpotidEO+0x2c (/path/bench)`; perf
    * prints no symbol without the address.
    */
  def parsePerfScript(text: String, executable: String): Vector[(Pc, Long)] =
    val Entry = raw"\s*[0-9a-f]+\s+(.+?)\+0x([0-9a-f]+)\s+\((.+)\)\s*".r
    text.linesIterator.collect {
      case Entry(symbol, offset, dso) if dso == executable || dso.endsWith("/" + executable) =>
        Pc(symbol, java.lang.Long.parseLong(offset, 16))
    }.toVector.groupMapReduce(identity)(_ => 1L)(_ + _).toVector

  /** The instructions of one function, with offsets from its start: LLVM's and GNU's objdump formats. */
  def parseObjdump(text: String): Vector[Instruction] =
    val Start = raw"([0-9a-f]+) <(.+)>:\s*".r
    val Line = raw"\s*([0-9a-f]+):\s+(.*?)\s*".r
    var base = -1L
    text.linesIterator.flatMap {
      case Start(address, _) =>
        if base < 0 then base = java.lang.Long.parseLong(address, 16)
        None
      case Line(address, instruction) if base >= 0 && instruction.nonEmpty =>
        Some(Instruction(java.lang.Long.parseLong(address, 16) - base, instruction.replaceAll("\\s+", " ")))
      case _ => None
    }.toVector

  def disassemble(executable: String, symbol: String): Vector[Instruction] =
    val (status, text) =
      if Samplers.isMac then Samplers.run("objdump", s"--disassemble-symbols=$symbol", "--no-show-raw-insn", executable)
      else Samplers.run("objdump", "-d", "--no-show-raw-insn", s"--disassemble=$symbol", executable)
    if status != 0 then Vector.empty else parseObjdump(text).take(4000)

  /** Results: per instruction of the hottest functions, the demangled function, offset and instruction as the
    * detail; the other functions as one line each, so that shares are of every sample.
    */
  def annotate(samples: Vector[(Pc, Long)], top: Int, executable: String): Vector[ProfilerResult] =
    def result(symbol: String, offset: Long, text: String, count: Long) = ProfilerResult(
      "asm",
      count.toDouble,
      "samples",
      AggregationPolicy.SUM,
      s"${Samplers.demangle(symbol)}\n$offset\n$text"
    )
    val bySymbol = samples.groupBy(_._1.symbol).toVector.map { case (symbol, pcs) => (symbol, pcs, pcs.map(_._2).sum) }
      .sortBy(-_._3)
    val annotated = bySymbol.take(top).flatMap { case (symbol, pcs, _) =>
      val instructions = disassemble(executable, symbol)
      if instructions.isEmpty then pcs.map { case (pc, n) => result(symbol, pc.offset, "<no disassembly>", n) }
      else
        val offsets = instructions.map(_.offset).toArray
        // Samples between listed instructions, as on variable-length instruction sets, go to the one before.
        val placed = pcs.groupMapReduce { case (pc, _) =>
          val found = java.util.Arrays.binarySearch(offsets, pc.offset)
          offsets(math.max(0, if found >= 0 then found else -found - 2))
        }(_._2)(_ + _)
        instructions.map(i => result(symbol, i.offset, i.text, placed.getOrElse(i.offset, 0L)))
    }
    annotated ++ bySymbol.drop(top).map { case (symbol, _, n) => result(symbol, -1, "", n) }

end AsmProfiler
