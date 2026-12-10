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
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}

import scala.jdk.CollectionConverters.*

import com.sun.management.ThreadMXBean
import org.openjdk.jmh.annotations.Mode

trait ProcessPlatform:
  def outputContext[A](options: Options)(body: => A): A = body

  def prepareWorker(): Unit = ()
  def processId: Long = java.lang.ProcessHandle.current().pid()
  def attachFork(process: Process): Long = 0L

  /** `established` tells whether the worker reported its own process id, i.e. set up its containment. */
  def releaseFork(process: Process, token: Long, established: => Boolean): Unit = ()
  def restoreCallerInterrupt(): Unit = Thread.currentThread().interrupt()
  def isCallerInterrupted: Boolean = Thread.currentThread().isInterrupted
  def ensureMeasurementHealthy(): Unit = WorkerContainment.check()
  def requestGC(): Unit = System.gc()
  def processorCount: Int = Runtime.getRuntime().availableProcessors()
  def validate(config: Configuration): Unit = ()
  def metadataSection: String = "native"
  def runtimeVersion: String = "native"
  def inventory: Vector[String] = Registry.names
  def buildMetadata: Vector[(String, String)] = Registry.buildInfo

  /** What the running program can report about its own build, for build tools that pass no build information. */
  def defaultBuildInfo: Seq[(String, String)] = Nil

  /** Where fork directories are created. */
  def temporaryDirectory: java.nio.file.Path = java.nio.file.Paths.get(System.getProperty("java.io.tmpdir"))

  /** The program arguments as the operating system passed them. */
  def commandLine(args: Array[String]): Array[String] = args

  /** The command starting a worker process for one benchmark; worker arguments follow it. */
  def workerCommand(suite: String, descriptor: Descriptor): Seq[String]

  /** JVM identity reported in JMH's result fields; `None` outside the JVM. */
  def jvmInfo: Option[JvmInfo] = None

  /** Profilers available with `-prof`, including those this platform cannot run. */
  def profilers: Vector[Profiler] = Vector(
    new GcProfiler(gcMemory),
    new MemPoolProfiler(memoryPools),
    new PausesProfiler(threadsUnsupported),
    PerfNormProfiler
  )

  /** Why profilers cannot run a thread beside the benchmark, or `None` when they can. */
  protected def threadsUnsupported: Option[String] = None

  /** Why the runtime reports no allocated bytes or memory pools, or `None` when it does. */
  protected def gcMetricsUnsupported: Option[String] = None

  /** Why collections cannot be counted, or `None` when they can. */
  protected def collectionUnsupported: Option[String] = None

  private lazy val threads: Option[ThreadMXBean] =
    ManagementFactory.getThreadMXBean() match
      case bean: ThreadMXBean if bean.isThreadAllocatedMemorySupported() =>
        if !bean.isThreadAllocatedMemoryEnabled() then bean.setThreadAllocatedMemoryEnabled(true)
        Some(bean)
      case _ => None

  private lazy val collectors = ManagementFactory.getGarbageCollectorMXBeans()

  /** [[GcProfiler]] through the thread and garbage collector MXBeans. */
  object gcMemory extends GcProfiler.ThreadCounters:
    def description: String = "GC profiling via standard MBeans"

    override def allocationUnsupported: Option[String] = gcMetricsUnsupported.orElse(
      Option.when(threads.isEmpty)("this runtime does not measure allocated memory per thread")
    )

    override def collectionUnsupported: Option[String] = ProcessPlatform.this.collectionUnsupported
    def threadAllocatedBytes(): Long = threads.get.getCurrentThreadAllocatedBytes()

    def collections(): (Long, Long) =
      var count = 0L
      var time = 0L
      val beans = collectors.iterator()
      while beans.hasNext do
        val bean = beans.next()
        val c = bean.getCollectionCount()
        val t = bean.getCollectionTime()
        // A collector reports -1 when it does not support the value.
        if c > 0 then count += c
        if t > 0 then time += t
      (count, time)

  /** [[MemPoolProfiler]] through the memory pool MXBeans. */
  object memoryPools extends MemPoolProfiler.Pools:
    private lazy val pools = ManagementFactory.getMemoryPoolMXBeans().asScala.toVector
    def description: String = "Memory pool/footprint profiling via standard MBeans"
    override def unsupported: Option[String] = gcMetricsUnsupported
    def resetPeaks(): Unit = pools.foreach(_.resetPeakUsage())
    def peaks(): Vector[(String, Double)] = pools.map(p => p.getName() -> p.getPeakUsage().getUsed().toDouble)
    def isCode(pool: String): Boolean = pool.contains("CodeHeap") || pool.contains("Code Cache")

  /** Build settings that make measurements unrepresentative, reported once per run. */
  def buildWarnings: Seq[String] = Nil

  def validateOutput(path: String): Unit =
    val file = Paths.get(path)
    require(
      !Files.exists(file) || Files.isRegularFile(file) || path == "/dev/null" || path.equalsIgnoreCase("NUL"),
      "Benchmark output destination must be a regular file: " + path
    )
    val destination = if Files.exists(file) then file else file.toAbsolutePath.getParent
    require(Files.isWritable(destination), "Benchmark output destination is not writable: " + path)

  def write(path: String, text: String): Unit =
    validateOutput(path)
    Files.write(Paths.get(path), text.getBytes(StandardCharsets.UTF_8)); ()

  def consoleStream(destination: java.io.PrintStream, channel: Int, budget: Long): java.io.PrintStream =
    new java.io.PrintStream(new BoundedConsole(destination, budget), true, "UTF-8")

  def forked(
      suite: String,
      descriptor: Descriptor,
      mode: Mode,
      config: Configuration,
      parameters: Map[String, String],
      warmups: Vector[WarmupRequest],
      failOnError: Boolean,
      observer: RunObserver
  ): Vector[IterationResult] = Main.forked(suite, descriptor, mode, config, parameters, warmups, failOnError, observer)

end ProcessPlatform
