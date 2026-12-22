package microbench.runtime

import java.util.concurrent.{Executors, TimeUnit}

import HarnessCompiler.{compile, compileReporting}
import microbench.AsyncCompletion
import org.junit.Assert.*
import org.junit.Test
import org.openjdk.jmh.annotations.Mode

class AsyncBenchmarkTest:

  /** Completes each invocation from another thread after `delayNanos`, recording fixture order. */
  final private class Delayed(delayNanos: Long, stopAfter: Int, control: IterationControl) extends AsyncInvocation:
    private val executor = Executors.newSingleThreadScheduledExecutor()
    @volatile var active = false
    var calls = 0
    var setups = 0
    var teardowns = 0
    var consumed = List.empty[Any]
    val hasFixtures = true

    def setup(): Unit =
      assertFalse(active); active = true; setups += 1

    def teardown(): Unit =
      assertTrue(active); active = false; teardowns += 1

    def start(completion: AsyncCompletion): Unit =
      assertTrue(active)
      calls += 1
      val call = calls
      if calls >= stopAfter then control.done = true
      executor.schedule((() => completion.succeed(call)): Runnable, delayNanos, TimeUnit.NANOSECONDS)

    def consume(value: Any): Unit = consumed ::= value
    def close(): Unit = executor.shutdownNow()

  @Test def blockingLoopTimesEachInvocationUntilItCompletes(): Unit =
    val delay = TimeUnit.MILLISECONDS.toNanos(2)
    for mode <- Vector(Mode.Throughput, Mode.AverageTime, Mode.SampleTime, Mode.SingleShotTime) do
      val control = new IterationControl(mode, 3, 1, TimeUnit.SECONDS.toNanos(1))
      val invocation = new Delayed(delay, 6, control)
      try
        val result = AsyncLoops.measure(control, new SamplingState, invocation)
        val expected = if mode == Mode.SingleShotTime then 3 else 6
        assertEquals(s"$mode invocations", expected.toLong, result.invocations)
        assertEquals(s"$mode calls", expected, invocation.calls)
        assertEquals(s"$mode setups", invocation.calls, invocation.setups)
        assertEquals(invocation.setups, invocation.teardowns)
        assertFalse(invocation.active)
        assertEquals("Every result is consumed in order", (1 to expected).toList, invocation.consumed.reverse)
        assertTrue(s"$mode measured ${result.elapsedNanos}ns", result.elapsedNanos >= expected * delay)
        if mode == Mode.SampleTime then
          assertEquals("One sample per batch", 2L, result.samples.entries.map(_._2).sum)
          assertTrue(result.samples.entries.forall(_._1 >= 3 * delay))
      finally invocation.close()

  private def immediate(control: IterationControl, body: AsyncCompletion => Unit): AsyncInvocation =
    new AsyncInvocation:
      val hasFixtures = false
      def setup(): Unit = ()
      def teardown(): Unit = ()
      def start(completion: AsyncCompletion): Unit = body(completion)
      def consume(value: Any): Unit = control.done = true

  @Test def synchronousCompletionFailureAndDuplicates(): Unit =
    val control = new IterationControl(Mode.AverageTime, 1, 1, 1000000L)
    val completed = immediate(
      control,
      completion =>
        completion.succeed(1); completion.fail(new Error)
    )
    assertEquals(1L, AsyncLoops.measure(control, new SamplingState, completed).invocations)

    val error = new IllegalStateException("failed result")
    val failing = immediate(new IterationControl(Mode.Throughput, 1, 1, 1000000L), _.fail(error))
    val thrown =
      try
        AsyncLoops.measure(new IterationControl(Mode.Throughput, 1, 1, 1000000L), new SamplingState, failing); null
      catch case t: Throwable => t
    assertSame("A failed result fails the benchmark with its error", error, thrown)

  @Test def waitingStopsWhenTheIterationFails(): Unit =
    val control = new IterationControl(Mode.Throughput, 1, 1, 1000000L)
    val never = immediate(control, _ => ())
    val aborted = new java.util.concurrent.TimeoutException("Benchmark iteration timed out")
    val coordinator = new Thread(() =>
      Thread.sleep(50); control.failure = aborted
    )
    coordinator.start()
    val thrown =
      try
        AsyncLoops.measure(control, new SamplingState, never); null
      catch case t: Throwable => t
    coordinator.join()
    assertSame(aborted, thrown)

  private val delayedFuture =
    """package bench
      |import scala.concurrent.{ExecutionContext, Future}
      |import microbench.*
      |@State(Scope.Benchmark) class Example {
      |  @Benchmark @AsyncBenchmark def delayed(): Future[Int] =
      |    Future { Thread.sleep(2); 1 }(using ExecutionContext.global)
      |}
      |""".stripMargin

  @Test def derivedFutureBenchmarkAwaitsCompletion(): Unit =
    compile(delayedFuture) { (success, output) =>
      assertTrue(success)
      HarnessCompiler.withLoader(output) { loader =>
        val suite = HarnessCompiler.suite(loader, "bench.Example")
        assertTrue(suite.metadata()(0).async)
        assertTrue(HarnessCompiler.inventory(loader, "bench.Example").forall(_.async))
        val descriptor = Descriptor.of(0, suite.metadata()(0), Some(Mode.AverageTime))
        val config = Configuration(
          warmupIterations = 0,
          measurementIterations = 1,
          measurementNanos = TimeUnit.MILLISECONDS.toNanos(50),
          forks = 0,
          unit = "MILLISECONDS"
        )
        val results = Execution.trial(suite, descriptor, Mode.AverageTime, config, Map.empty)
        assertTrue(s"Score ${results.head.score} ms/op", results.head.score >= 2.0)
      }
    }

  @Test def adaptersComeFromTheClassItsCompanionOrImplicitScope(): Unit =
    def source(placement: String, member: String, companion: String) =
      s"""package bench
         |import microbench.*
         |final class Box(val value: Int)
         |$placement
         |class Example $member
         |object Example $companion
         |""".stripMargin
    val instance = "given AsyncResult[Box] = (box: Box, completion: AsyncCompletion) => completion.succeed(box.value)"
    val benchmark = "@Benchmark @AsyncBenchmark def run(): Box = new Box(1)"
    for (placement, member, companion) <- Vector(
        ("", s"{ $instance; $benchmark }", ""),
        ("", s"{ $benchmark }", s"{ $instance }"),
        (s"trait Adapter { $instance }", s"extends Adapter { $benchmark }", "")
      )
    do
      compile(source(placement, member, companion)) { (success, output) =>
        assertTrue(s"$placement $member $companion", success)
        HarnessCompiler.withLoader(output) { loader =>
          val suite = HarnessCompiler.suite(loader, "bench.Example")
          val descriptor = Descriptor.of(0, suite.metadata()(0), Some(Mode.SingleShotTime))
          val config = descriptor.resolve(Configuration(warmupIterations = 0, measurementIterations = 1, forks = 0))
          assertEquals(1, Execution.trial(suite, descriptor, Mode.SingleShotTime, config, Map.empty).size)
        }
      }
    compile(source("", s"{ $benchmark }", "")) { (success, _) =>
      assertFalse("A result without an AsyncResult must be rejected", success)
    }
    compile(source("", "{ @Benchmark @AsyncBenchmark def run(): Unit = () }", "")) { (success, _) =>
      assertFalse("An asynchronous benchmark must return its result", success)
    }

  end adaptersComeFromTheClassItsCompanionOrImplicitScope

  @Test def completionStagesAreBuiltInOnTheJvm(): Unit =
    compile(
      """package bench
        |import java.util.concurrent.{CompletableFuture, CompletionStage}
        |import microbench.*
        |class Example {
        |  @Benchmark @AsyncBenchmark def stage(): CompletionStage[Integer] =
        |    CompletableFuture.supplyAsync(() => Integer.valueOf(1))
        |  @Benchmark @AsyncBenchmark def failed(): CompletableFuture[Integer] =
        |    CompletableFuture.supplyAsync(() => throw new IllegalStateException("stage failure"))
        |}
        |""".stripMargin
    ) { (success, output) =>
      assertTrue(success)
      HarnessCompiler.withLoader(output) { loader =>
        val suite = HarnessCompiler.suite(loader, "bench.Example")
        def run(index: Int) =
          val descriptor = Descriptor.of(index, suite.metadata()(index), Some(Mode.SingleShotTime))
          val config = descriptor.resolve(Configuration(warmupIterations = 0, measurementIterations = 1, forks = 0))
          Execution.trial(suite, descriptor, Mode.SingleShotTime, config, Map.empty)
        val names = suite.metadata().map(_.name.split('.').last).toVector
        assertEquals(1, run(names.indexOf("stage")).size)
        val error =
          try
            run(names.indexOf("failed")); null
          catch case t: Throwable => t
        assertTrue(s"The CompletionException is unwrapped: $error", error.isInstanceOf[IllegalStateException])
      }
    }

  @Test def synchronousBenchmarksReturningAwaitableResultsWarn(): Unit =
    compileReporting(delayedFuture.replace("@AsyncBenchmark ", "")) { (success, _, warnings) =>
      assertTrue(success)
      assertTrue(warnings.mkString("\n"), warnings.exists(_.contains("is not an @AsyncBenchmark")))
    }
    compileReporting(delayedFuture) { (success, _, warnings) =>
      assertTrue(success)
      assertFalse(warnings.mkString("\n"), warnings.exists(_.contains("is not an @AsyncBenchmark")))
    }

end AsyncBenchmarkTest
