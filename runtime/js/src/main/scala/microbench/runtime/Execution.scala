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

import scala.scalajs.js
import scala.util.{Failure, Success, Try}

import org.openjdk.jmh.annotations.Mode
import org.openjdk.jmh.infra.Blackhole

object Execution extends MeasurementMath:

  def trial(
      suite: Suite,
      descriptor: Descriptor,
      mode: Mode,
      configuration: Configuration,
      parameters: Map[String, String],
      progress: (Int, Long) => Unit = (_, _) => (),
      retainCompletedOnFailure: Boolean = false,
      observer: TrialObserver = TrialObserver.Disabled
  ): Vector[IterationResult] =
    val callbacks = reporting(observer)
    BenchmarkOutput.user {
      val run =
        new Trial(suite, descriptor, mode, configuration, parameters, progress, retainCompletedOnFailure, callbacks)
      while run.next() do run.measureSync()
      run.complete()
    }

  /** [[trial]] for benchmarks that may be asynchronous: iterations of an `@AsyncBenchmark` are measured on the event
    * loop, and `done` is called once the trial ends. Between iterations the event loop runs pending tasks, outside
    * the measured time.
    */
  def trialAsync(
      suite: Suite,
      descriptor: Descriptor,
      mode: Mode,
      configuration: Configuration,
      parameters: Map[String, String],
      progress: (Int, Long) => Unit = (_, _) => (),
      retainCompletedOnFailure: Boolean = false,
      observer: TrialObserver = TrialObserver.Disabled
  )(done: Try[Vector[IterationResult]] => Unit): Unit =
    if !descriptor.async then
      done(Try(trial(suite, descriptor, mode, configuration, parameters, progress, retainCompletedOnFailure, observer)))
    else
      val caller = BenchmarkOutput.scope()
      val callbacks = reporting(observer)
      BenchmarkOutput.user {
        val user = BenchmarkOutput.scope()
        def finish(result: Try[Vector[IterationResult]]): Unit = caller(done(result))
        def iterate(run: Trial): Unit =
          if run.next() then run.measureAsync(user, () => yieldThen(user(iterate(run))))
          else finish(Try(run.complete()))
        Try(new Trial(
          suite,
          descriptor,
          mode,
          configuration,
          parameters,
          progress,
          retainCompletedOnFailure,
          callbacks
        ))
          .fold(error => finish(Failure(error)), iterate)
      }

  /** Lets the event loop run pending tasks, such as stray work of the last iteration, before `body`. */
  private def yieldThen(body: => Unit): Unit =
    js.Dynamic.global.setImmediate((() => body): js.Function0[Unit])
    ()

  private def reporting(observer: TrialObserver): TrialObserver =
    val reporting = BenchmarkOutput.console
    if observer eq TrialObserver.Disabled then observer
    else
      new TrialObserver:
        def iteration(warmup: Boolean, index: Int): Unit =
          BenchmarkOutput.withConsole(reporting)(observer.iteration(warmup, index))
        def iterationResult(warmup: Boolean, index: Int, result: IterationResult): Unit =
          BenchmarkOutput.withConsole(reporting)(observer.iterationResult(warmup, index, result))

  /** One trial, iteration by iteration. The synchronous and the asynchronous driver run the same steps:
    * `next()` before each iteration, one measurement, and `complete()` after the last.
    */
  final private class Trial(
      suite: Suite,
      descriptor: Descriptor,
      mode: Mode,
      configuration: Configuration,
      parameters: Map[String, String],
      progress: (Int, Long) => Unit,
      retainCompletedOnFailure: Boolean,
      observer: TrialObserver
  ):
    private val d = descriptor.configured(configuration)
    private val resolved = d.resolve(configuration)
    private val c = if mode == Mode.SingleShotTime then resolved.copy(synchIterations = false) else resolved
    Platform.validate(c)
    private val trialStart = System.currentTimeMillis()
    private var measurementStart = if c.warmupIterations == 0 then trialStart else 0L
    private var warmupOperations = 0L
    private var measurementOperations = 0L
    private val profilers = Profilers.sessions(c.profilers, 1)
    private val observing = observer ne TrialObserver.Disabled
    private def before(iteration: Int): Unit = if observing then TrialObserver.before(observer, c, iteration)

    private def after(iteration: Int, raw: RawResult, profiles: Vector[ProfilerResult]): Unit =
      if observing then TrialObserver.after(observer, mode, c, iteration, Vector(raw), profiles)

    private var lastProfiles = Vector.empty[ProfilerResult]
    before(0)
    if c.doGC then Platform.requestGC()

    private val firstControl = new IterationControl(
      mode,
      if c.warmupIterations > 0 then c.warmupBatchSize else c.measurementBatchSize,
      c.operationsPerInvocation,
      if c.warmupIterations > 0 then c.warmupNanos else c.measurementNanos
    )

    if mode == Mode.SingleShotTime then firstControl.notifyControl.stopMeasurement = true
    private val threadParams = d.worker(0, c.threads)
    private val definitions = d.workerStates(threadParams)
    private val storage = new Array[StateSlot](d.states.map(_.id).max + 1)

    private def startDeadline(control: IterationControl, duration: Long): Unit =
      control.deadline = System.nanoTime() + duration
      org.openjdk.jmh.infra.ControlSupport.deadline(control.notifyControl, control.deadline)

    // With synchronization disabled, the host timer includes state/fixture startup.
    if !c.synchIterations && mode != Mode.SingleShotTime then startDeadline(firstControl, firstControl.durationNanos)

    definitions.foreach { state =>
      val instance = suite.instantiate(state.id)
      state.parameters.foreach(p => suite.assign(state.id, instance, p.name, parameters(p.name)))
      storage(state.id) = new StateSlot(instance, state.shared)
    }

    private val benchmarkParams = Infrastructure.benchmark(d, mode, c, parameters)

    private val env = new Environment(
      suite,
      storage,
      new Blackhole(Blackhole.Challenge),
      threadParams,
      benchmarkParams,
      if c.warmupIterations > 0 then benchmarkParams.getWarmup() else benchmarkParams.getMeasurement()
    )

    env.notifyControl = firstControl.notifyControl
    private val initialized = scala.collection.mutable.ArrayBuffer.empty[Int]
    private var failure: Throwable = null
    private val measured = Vector.newBuilder[IterationResult]
    private var lastRaw: RawResult = null
    private var activeIteration = 0
    private val iterations = c.warmupIterations + c.measurementIterations

    // State of the iteration under way.
    private var iteration = -1
    private var warmup = false
    private var duration = 0L
    private var batch = 0
    private var control: IterationControl = null
    private val active = scala.collection.mutable.ArrayBuffer.empty[Int]
    private var start = 0L

    /** Code outside an iteration's own failure handling, as in JMH's generated epilogue. */
    private def guarded(body: => Unit): Unit =
      try body
      catch case t: Throwable => failure = t

    /** Prepares the next iteration; false once the trial has no iteration left or has failed. */
    def next(): Boolean =
      guarded {
        if iteration == -1 then definitions.foreach { state => env.fixture(state.id, 0, true); initialized += state.id }
        else iterationEnd()
        iteration += 1
        if iteration < iterations && failure == null then iterationStart()
      }
      iteration < iterations && failure == null

    private def iterationStart(): Unit =
      activeIteration = iteration
      if iteration > 0 then before(iteration)
      if iteration == c.warmupIterations && iteration > 0 then measurementStart = System.currentTimeMillis()
      if c.doGC && iteration > 0 then Platform.requestGC()
      warmup = iteration < c.warmupIterations
      env.iterationParams = if warmup then benchmarkParams.getWarmup() else benchmarkParams.getMeasurement()
      duration = if warmup then c.warmupNanos else c.measurementNanos
      batch = if warmup then c.warmupBatchSize else c.measurementBatchSize
      progress(iteration, ForkProgress.budget(duration, c.timeoutNanos))
      control =
        if iteration == 0 then firstControl
        else new IterationControl(mode, batch, c.operationsPerInvocation, duration)
      control.synchIterations = c.synchIterations
      env.notifyControl = control.notifyControl
      if mode == Mode.SingleShotTime then control.notifyControl.stopMeasurement = true
      if !c.synchIterations && mode != Mode.SingleShotTime && iteration > 0 then startDeadline(control, duration)
      active.clear()

    private var raw: RawResult = null
    private var profiles = Vector.empty[ProfilerResult]
    private var allOperations = 0L

    /** Fixtures and profilers before the measured loop. */
    private def beforeMeasure(): Unit =
      raw = null
      profiles = Vector.empty
      allOperations = 0L
      profilers.foreach(_.iterationStart(!warmup))
      definitions.foreach { state => env.fixture(state.id, 1, true); active += state.id }
      suite.resetAuxiliary(d.index, env)
      start = System.nanoTime()
      if c.synchIterations && mode != Mode.SingleShotTime then startDeadline(control, duration)

    /** Checks and fixtures after the measured loop. */
    private def afterMeasure(result: RawResult): Unit =
      raw = result
      if System.nanoTime() - start > ForkProgress.budget(duration, c.timeoutNanos) then
        throw new java.util.concurrent.TimeoutException("Benchmark iteration timed out")
      require(
        raw.invocations > 0 && raw.elapsedNanos >= 0 &&
          (mode == Mode.SingleShotTime || raw.elapsedNanos > 0),
        "No measurable work or invalid clock interval"
      )
      active.reverseIterator.foreach(id => env.fixture(id, 1, false))
      allOperations = operations(mode, c, Vector(raw), batch, all = true)
      profiles = Profilers.iterationStop(profilers, allOperations)

    def measureSync(): Unit =
      try
        beforeMeasure()
        afterMeasure(suite.measure(d.index, env, control))
      catch case t: Throwable => failure = t

    /** Measures the iteration, then calls `continue`: from a completion callback, or at once when the iteration does
      * not start or the benchmark is synchronous. Callbacks run benchmark code in the `user` console scope.
      */
    def measureAsync(user: BenchmarkOutput.Scope, continue: () => Unit): Unit =
      var invocation: AsyncInvocation = null
      try
        beforeMeasure()
        invocation = suite.asyncInvocation(d.index, env)
        if invocation == null then afterMeasure(suite.measure(d.index, env, control))
      catch case t: Throwable => failure = t
      if failure != null || invocation == null then continue()
      else
        AsyncLoops.run(
          control,
          env.sampling,
          invocation,
          user,
          result =>
            try afterMeasure(result)
            catch case t: Throwable => failure = t
            continue()
          ,
          error =>
            failure = error; continue()
        )

    private def iterationEnd(): Unit =
      if failure == null then
        lastRaw = raw
        val captured = if iteration != iterations - 1 then d.capture(suite, env, raw) else raw
        if warmup then warmupOperations += allOperations
        else
          measurementOperations += allOperations
          measured += IterationResult(aggregate(mode, c, Vector(raw)), Vector(captured), profiles = profiles)
        lastProfiles = profiles
        if iteration != iterations - 1 then after(iteration, captured, profiles)

    /** Ends the trial after its last iteration, or its first failure. */
    def complete(): Vector[IterationResult] =
      // As in JMH's generated epilogue, a user failure skips later user fixtures.
      // Stop at the first teardown failure and preserve that primary exception.
      guarded {
        if failure == null then initialized.reverseIterator.foreach(id => env.fixture(id, 0, false))
      }
      val collected = Profilers.finish(profilers, c.warmupIterations, measured.result())
      var lastCaptured: RawResult = null
      if failure == null then
        try if lastRaw != null then lastCaptured = d.capture(suite, env, lastRaw)
        catch case error: Throwable => failure = error
      if failure != null then
        if retainCompletedOnFailure then
          val prefix = measured.result().take(math.max(0, activeIteration - c.warmupIterations))
          failure.addSuppressed(new CompletedIterations(prefix.map(_.copy(trial = None))))
        throw failure
      if lastCaptured != null then after(iterations - 1, lastCaptured, lastProfiles)
      val finalized = if collected.nonEmpty && d.counters.nonEmpty then
        val last = collected.last
        collected.updated(collected.size - 1, last.copy(workers = Vector(lastCaptured)))
      else collected
      val metadata =
        TrialMetadata(trialStart, measurementStart, System.currentTimeMillis(), warmupOperations, measurementOperations)
      finalized.map(_.copy(trial = Some(metadata)))

  end Trial

end Execution
