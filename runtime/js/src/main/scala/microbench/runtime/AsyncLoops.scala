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

import org.openjdk.jmh.annotations.Mode

/** The measured loop of an `@AsyncBenchmark` on the single JS event loop, which must never block.
  *
  * One invocation is in flight at a time. Its time runs from just before the call until its completion callback reads
  * the clock. The next invocation starts from that callback without yielding to the event loop, or, when results
  * complete before `subscribe` returns, from a loop that does not grow the stack. Counting, batching and sampling follow
  * [[Loops.run]]; with one benchmark thread, synchronized iterations need no warmup or cooldown invocations.
  */
object AsyncLoops:

  /** Generated harnesses call this from the synchronous `Suite.measure`, which runs in process with `forks = 0`. */
  def measure(control: IterationControl, sampling: SamplingState, invocation: AsyncInvocation): RawResult =
    throw new UnsupportedOperationException(
      "@AsyncBenchmark benchmarks need forks >= 1 on Scala.js and Wasm: an in-process run cannot wait for them"
    )

  /** Runs one iteration and calls `done` with its result, or `failed` with the benchmark's failure. Code that a
    * completion callback runs, including `done` and `failed`, runs in `scope`.
    */
  def run(
      control: IterationControl,
      sampling: SamplingState,
      invocation: AsyncInvocation,
      scope: BenchmarkOutput.Scope,
      done: RawResult => Unit,
      failed: Throwable => Unit
  ): Unit =
    require(control.threadCount == 1, "Scala.js runs one benchmark thread")
    new Driver(control, sampling, invocation, scope, done, failed).begin()

  final private class Driver(
      control: IterationControl,
      sampling: SamplingState,
      invocation: AsyncInvocation,
      scope: BenchmarkOutput.Scope,
      done: RawResult => Unit,
      failed: Throwable => Unit
  ) extends microbench.AsyncCompletion:
    private val sampleTime = control.mode == Mode.SampleTime
    private val singleShot = control.mode == Mode.SingleShotTime
    private val synchronized = control.synchIterations && !singleShot
    private val batchSize = control.batchSize
    private val samples = new SampleBuffer
    private var random = System.nanoTime().toInt
    private var mask = sampling.mask
    private var stride = 0
    private val target = (control.durationNanos / 1000000L * 20).toInt

    private var operations = 0L
    private var elapsed = 0L
    private var batch = 0L
    private var inBatch = 0

    private var start = 0L
    private var pending = false
    private var completed = false
    private var starting = false
    private var end = 0L
    private var value: Any = null
    private var error: Throwable = null

    def begin(): Unit =
      if synchronized && control.started.incrementAndGet() == control.threadCount then control.announceReady()
      control.notifyControl.startMeasurement = true
      if singleShot && (batchSize <= 0 || control.done) then finish() else loop()

    def succeed(result: Any): Unit = complete(result, null)
    def fail(failure: Throwable): Unit = complete(null, if failure == null then new NullPointerException else failure)

    private def complete(result: Any, failure: Throwable): Unit =
      val now = System.nanoTime()
      // Only the first completion of the invocation in flight counts.
      if pending then
        pending = false
        end = now; value = result; error = failure
        completed = true
        // A completion from the event loop continues in the console scope of the benchmark.
        if !starting then scope(loop())

    /** Records completed invocations and starts the next ones until one is in flight or the iteration ends. */
    private def loop(): Unit =
      var running = true
      while running do
        if completed then
          completed = false
          val failure = error
          val result = value
          value = null; error = null
          if failure == null then
            try
              invocation.consume(result)
              if invocation.hasFixtures then invocation.teardown()
              record(end - start)
            catch
              case t: Throwable =>
                failed(t); return
          else
            failed(failure); return
          if finished then
            finish(); return
        if invocation.hasFixtures then
          try invocation.setup()
          catch
            case t: Throwable =>
              failed(t); return
        pending = true
        starting = true
        start = System.nanoTime()
        try invocation.start(this)
        catch
          case t: Throwable =>
            pending = false; starting = false
            failed(t); return
        starting = false
        // An asynchronous completion re-enters through `complete`.
        running = completed
      end while

    end loop

    private def record(duration: Long): Unit =
      elapsed += duration
      if sampleTime then
        batch += duration
        inBatch += 1
        if inBatch == batchSize then
          random = random * 1664525 + 1013904223
          if (random & mask) == 0 then
            samples.add(batch / control.operationsPerInvocation)
            val previousStride = stride
            stride += 1
            if previousStride > target then
              samples.half(); stride = 0; mask = (mask << 1) | 1
          operations += 1
          batch = 0; inBatch = 0
      else operations += 1

    /** Whether the iteration ends after the operation just recorded. */
    private def finished: Boolean =
      if singleShot then operations >= batchSize || control.done
      else if sampleTime then inBatch == 0 && control.expired
      else control.expired

    private def finish(): Unit =
      control.notifyControl.stopMeasurement = true
      if synchronized then control.finished.incrementAndGet()
      val invocations = if sampleTime then operations * batchSize else operations
      // A clock that did not advance over an operation still measured work.
      done(RawResult(invocations, math.max(1L, elapsed), samples, allInvocations = invocations))

  end Driver

end AsyncLoops
