package microbench.runtime

import java.nio.file.Files

import org.junit.Assert.*
import org.junit.Test
import org.openjdk.jmh.annotations.Mode
import org.openjdk.jmh.results.AggregationPolicy
import org.openjdk.jmh.results.AggregationPolicy.{AVG as Avg, MAX as Max, SUM as Sum}

/** Allocates one `long[16]` per operation: 144 bytes with a 16-byte array header. */
object AllocatingSuite extends Suite:
  @volatile var sink: AnyRef = null

  def metadata(): Array[BenchmarkMetadata] = Array(
    BenchmarkMetadata(
      "profilers.Allocating.run",
      Vector(Mode.AverageTime),
      Vector(StateDefinition(0, shared = false, Vector.empty, Vector.empty))
    )
  )

  def instantiate(state: Int): AnyRef = new Object
  def assign(state: Int, target: AnyRef, parameter: String, value: String): Unit = ()
  def setup(state: Int, level: Int, target: AnyRef, environment: Environment): Unit = ()
  def teardown(state: Int, level: Int, target: AnyRef, environment: Environment): Unit = ()

  def measure(benchmark: Int, environment: Environment, control: IterationControl): RawResult =
    Loops.run(control, environment.sampling, false, { sink = new Array[Long](16) }, (), (), control.notifyControl)

class ProfilerTest:

  private def iteration(profiles: ProfilerResult*): IterationResult =
    IterationResult(1.0, Vector(RawResult(10, 10, new SampleBuffer)), profiles = profiles.toVector)

  @Test def profilersAreParsedAndCrossTheForkBoundary(): Unit =
    val options = Options.parse(Array("-prof", "gc", "-prof", "gc:alloc=false"))
    val c = options.configuration(Configuration())
    assertEquals(Vector("gc", "gc:alloc=false"), c.profilers)
    // Forks receive the resolved configuration as overrides.
    val forked = Options(overrides = Configuration.overrides(c)).configuration(Configuration())
    assertEquals(c.profilers, forked.profilers)
    assertTrue(WarmupRequest.configuration(c).profilers.isEmpty)
    assertEquals(("gc", Map("alloc" -> "false", "x" -> "true")), Profilers.parse("gc:alloc=false;x"))

  @Test def unknownProfilersAndOptionsAreRejected(): Unit =
    def rejected(spec: String): String =
      assertThrows(classOf[IllegalArgumentException], () => Options.parse(Array("-prof", spec))).getMessage
    assertTrue(rejected("nonexistent").contains("Unknown profiler"))
    assertTrue(rejected("gc:churn=true").contains("Unknown option churn"))
    assertTrue(Profilers.listing.contains("gc: GC profiling"))

  @Test def profilerResultsSurviveTheWorkerProtocol(): Unit =
    val path = Files.createTempFile("benchmark-profiles", ".bin")
    try
      val results = Vector(
        iteration(
          ProfilerResult("gc.count", 2, "counts", Sum),
          ProfilerResult("λ", Double.NaN, "B/op", Max),
          ProfilerResult("stack", 3, "samples", Sum, "RUNNABLE\na.B.c")
        )
      )
      Main.writeResults(path, results)
      val read = Main.readResults(path)
      assertEquals(results.head.profiles.map(_.label), read.head.profiles.map(_.label))
      assertTrue(read.head.profiles(1).value.isNaN)
      assertEquals(results.head.profiles.head, read.head.profiles.head)
      assertEquals(results.head.profiles(2), read.head.profiles(2))
    finally Files.deleteIfExists(path)

  @Test def secondaryResultsAggregateAsJmhScalarResults(): Unit =
    val d = Descriptor.of(0, AllocatingSuite.metadata()(0))
    val forks = Vector(
      Vector(
        iteration(ProfilerResult("gc.count", 2, "counts", Sum), ProfilerResult("gc.alloc.rate.norm", 10, "B/op", Avg)),
        iteration(ProfilerResult("gc.count", 0, "counts", Sum), ProfilerResult("gc.alloc.rate.norm", 12, "B/op", Avg))
      ),
      Vector(
        iteration(
          ProfilerResult("gc.count", 3, "counts", Sum),
          ProfilerResult("gc.alloc.rate.norm", 14, "B/op", Avg),
          ProfilerResult("gc.time", 7, "ms", Max)
        )
      )
    )
    val run = RunResult(d, Mode.AverageTime, d.configuration, Map.empty, forks, ClockCalibration(1, 1))
    val secondary = run.secondaryResults.toMap
    assertEquals(Vector("gc.alloc.rate.norm", "gc.count", "gc.time"), run.secondaryResults.map(_._1))
    val count = secondary("gc.count")
    assertEquals(5.0, count.score, 0.0)
    assertTrue(count.scoreError.isNaN)
    assertEquals("counts", count.unit)
    assertEquals("profilers.Allocating.run:gc.count", count.descriptor.name)
    // MAX: no error.
    assertEquals(7.0, secondary("gc.time").score, 0.0)
    assertTrue(secondary("gc.time").scoreError.isNaN)
    assertEquals(1L, secondary("gc.time").statistics.count)
    val norm = secondary("gc.alloc.rate.norm")
    assertEquals(12.0, norm.score, 1e-12)
    assertEquals("B/op", norm.unit)
    assertTrue(norm.scoreError > 0)
    val json = Reports.json(Vector(run))
    assertTrue(json, json.contains("\"gc.count\":{\"score\":5.0"))

  end secondaryResultsAggregateAsJmhScalarResults

  @Test def everyWorkerThreadsAllocationIsCounted(): Unit =
    val d = Descriptor.of(0, AllocatingSuite.metadata()(0))
    for threads <- Vector(1, 3) do
      val c = d.configuration.copy(
        warmupIterations = 1,
        measurementIterations = 2,
        warmupNanos = 50000000L,
        measurementNanos = 50000000L,
        threads = threads,
        profilers = Vector("gc")
      )
      val results = Execution.trial(AllocatingSuite, d, Mode.AverageTime, c, Map.empty)
      assertEquals(2, results.size)
      results.foreach { result =>
        val norm = result.profiles.find(_.label == "gc.alloc.rate.norm").get.value
        assertEquals(s"$threads threads", 144.0, norm, 0.5)
        assertTrue(result.profiles.exists(p => p.label == "gc.count" && p.value >= 0))
      }

  @Test def mempoolReportsEveryPoolCodeAndTotal(): Unit =
    val results = MemPoolProfiler.results(
      Vector("Eden" -> 2048.0, "CodeHeap 'profiled'" -> 1024.0, "CodeHeap 'non-profiled'" -> 1024.0),
      _.startsWith("CodeHeap")
    )
    assertEquals(
      Vector(
        "mempool.Eden.used" -> 2.0,
        "mempool.CodeHeap 'profiled'.used" -> 1.0,
        "mempool.CodeHeap 'non-profiled'.used" -> 1.0,
        "mempool.total.codeheap.used" -> 2.0,
        "mempool.total.used" -> 4.0
      ),
      results.map(r => r.label -> r.value)
    )
    assertTrue(results.forall(r => r.unit == "KiB" && r.policy == Max))
    assertTrue(Profilers.listing.contains("mempool: Memory pool"))

  @Test def stackProfilesAreSummedAndReportedAsText(): Unit =
    val d = Descriptor.of(0, AllocatingSuite.metadata()(0))
    def stack(count: Double, detail: String) = ProfilerResult("stack", count, "samples", Sum, detail)
    val forks = Vector(
      Vector(iteration(stack(6, "RUNNABLE\nhot"), stack(1, "RUNNABLE\ncold"))),
      Vector(iteration(stack(3, "RUNNABLE\nhot"), stack(1, "RUNNABLE\ncold"), stack(1, "WAITING\npark")))
    )
    val run = RunResult(d, Mode.AverageTime, d.configuration, Map.empty, forks, ClockCalibration(1, 1))
    // Text profiles are not scalar secondary results.
    assertTrue(run.secondaryResults.isEmpty)
    assertEquals(
      Vector("stack" -> Vector("RUNNABLE\nhot" -> 9.0, "RUNNABLE\ncold" -> 2.0, "WAITING\npark" -> 1.0)),
      run.profileDetails
    )
    val report = ProfileReport.renderAll(Vector(run))
    assertTrue(report, report.contains("12 samples, 3 distinct entries"))
    assertTrue(report, report.contains(" 91.7%         RUNNABLE"))
    assertTrue(report, report.contains(" 75.0%  81.8% hot"))
    assertTrue(report, report.contains("....[Thread state: WAITING]"))

  @Test def perfStatCountsAreNormalizedPerOperation(): Unit =
    val output = """# started on Fri Dec 11 10:00:00 2026
                   |
                   |1500.25,msec,task-clock,1500250000,100.00,1.000,CPUs utilized
                   |3000000000,,cycles:u,1500250000,100.00,,
                   |2000000000,,instructions:u,1500250000,100.00,0.67,insn per cycle
                   |1000000000,,instructions:u,750000000,50.00,,
                   |<not supported>,,L1-icache-load-misses:u,0,100.00,,
                   |""".stripMargin
    val counts = PerfNormProfiler.parse(output).toMap
    assertEquals(Map("task-clock" -> 1500.25, "cycles:u" -> 3e9, "instructions:u" -> 3e9), counts)
    val results = PerfNormProfiler.normalize(counts.toVector, 1000).map(r => r.label -> r).toMap
    assertEquals(1.50025, results("task-clock").value, 1e-12)
    assertEquals("#/op", results("instructions:u").unit)
    assertEquals(3e6, results("instructions:u").value, 0.0)
    assertEquals(1.0, results("CPI").value, 0.0)
    assertEquals("insns/clk", results("IPC").unit)

  @Test def pauseThresholdIsCalibratedOncePerPeriod(): Unit =
    val threshold = PausesProfiler.calibrated(50000L)
    assertTrue(threshold.toString, threshold > 0)
    assertEquals(threshold, PausesProfiler.calibrated(50000L))

  @Test def assemblyProfilesAnnotateTheHottestFunctions(): Unit =
    def hot(offset: Long, text: String) = ProfileReport.AssemblyLine("Stacks.hotSpot", Some(offset -> text))
    val lines = Vector(
      hot(0, "movsd") -> 10.0,
      hot(4, "sqrtsd %xmm0, %xmm0") -> 80.0,
      hot(8, "ret") -> 0.0,
      ProfileReport.AssemblyLine("Stacks.coldSpot", None) -> 10.0
    )
    val report = ProfileReport.renderAssembly("bench", lines.map((line, samples) => line.encode -> samples))
    assertTrue(report, report.contains("100 samples"))
    assertTrue(report, report.contains("....[Hottest region 1]"))
    assertTrue(report, report.contains(" 80.00%  +0x0004: sqrtsd %xmm0, %xmm0"))
    assertTrue(report, report.contains("         +0x0008: ret"))
    assertTrue(report, report.contains(" 90.00%  Stacks.hotSpot"))
    assertTrue(report, report.contains(" 10.00%  Stacks.coldSpot"))
    assertFalse(report, report.contains("....[Hottest region 2]"))

end ProfilerTest
