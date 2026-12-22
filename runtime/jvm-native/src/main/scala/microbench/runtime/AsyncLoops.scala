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

import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.locks.LockSupport

import org.openjdk.jmh.annotations.Mode

/** The measured loop of an `@AsyncBenchmark` on threads that may block.
  *
  * One invocation is in flight at a time. Its time runs from just before the call until its completion callback reads
  * the clock, so the benchmark thread's wake-up after completion is not measured. Counting, batching, sampling and the
  * synchronized warmup and cooldown of [[Loops.run]] are kept.
  */
object AsyncLoops:

  /** How long the benchmark thread parks before it checks for a failed iteration again. */
  private val ParkNanos = 10000000L

  /** The completion of one invocation, awaited by the benchmark thread. */
  final private class Waiter(owner: Thread) extends microbench.AsyncCompletion:
    private val completed = new AtomicBoolean
    @volatile private var finished = false
    private var end = 0L
    private var value: Any = null
    private var error: Throwable = null

    def reset(): Unit =
      completed.set(false); finished = false; value = null; error = null

    def succeed(result: Any): Unit = complete(result, null)
    def fail(failure: Throwable): Unit = complete(null, if failure == null then new NullPointerException else failure)

    private def complete(result: Any, failure: Throwable): Unit =
      val now = System.nanoTime()
      // Only the first completion counts; the fields are published by the volatile write.
      if completed.compareAndSet(false, true) then
        end = now; value = result; error = failure
        finished = true
        if Thread.currentThread() ne owner then LockSupport.unpark(owner)

    /** Waits for the completion and returns its time stamp, consuming the result. */
    def await(control: IterationControl, invocation: AsyncInvocation): Long =
      while !finished do
        val failure = control.failure
        if failure != null then throw failure
        if !finished then LockSupport.parkNanos(this, ParkNanos)
      if error != null then throw error
      invocation.consume(value)
      end

  end Waiter

  def measure(control: IterationControl, sampling: SamplingState, invocation: AsyncInvocation): RawResult =
    Platform.requireAsyncWaiting()
    val waiter = new Waiter(Thread.currentThread())
    val fixtures = invocation.hasFixtures

    /** One invocation, with its fixtures outside the timed span. Returns its duration. */
    def once(): Long =
      if fixtures then invocation.setup()
      waiter.reset()
      val start = System.nanoTime()
      invocation.start(waiter)
      val elapsed = waiter.await(control, invocation) - start
      if fixtures then invocation.teardown()
      elapsed

    var extraInvocations = 0L
    val synchronized = control.synchIterations && control.mode != Mode.SingleShotTime
    if synchronized then
      if control.started.incrementAndGet() == control.threadCount then control.announceReady()
      while control.started.get() < control.threadCount && control.failure == null do
        once(); extraInvocations += 1
    control.notifyControl.startMeasurement = true
    val samples = new SampleBuffer
    var operations = 0L
    var elapsed = 0L
    val batchSize = control.batchSize
    val result = if control.mode == Mode.SingleShotTime then
      while operations < batchSize && !control.done do
        elapsed += once(); operations += 1
      RawResult(operations, elapsed, samples)
    else if control.mode == Mode.SampleTime then
      var random = System.nanoTime().toInt
      var mask = sampling.mask
      var stride = 0
      val target = (control.durationNanos / 1000000L * 20).toInt
      var running = true
      while running do
        random = random * 1664525 + 1013904223
        var batch = 0L
        var b = 0
        while b < batchSize do
          batch += once(); b += 1
        elapsed += batch
        if (random & mask) == 0 then
          samples.add(batch / control.operationsPerInvocation)
          val previousStride = stride
          stride += 1
          if previousStride > target then
            samples.half(); stride = 0; mask = (mask << 1) | 1
        operations += 1
        running = !control.done
      RawResult(operations * batchSize, elapsed, samples)
    else
      var running = true
      while running do
        elapsed += once(); operations += 1
        running = !control.done
      RawResult(operations, elapsed, samples)
    control.notifyControl.stopMeasurement = true
    if synchronized then
      control.finished.incrementAndGet()
      while control.finished.get() < control.threadCount && control.failure == null do
        once(); extraInvocations += 1
    // A clock that did not advance over an operation still measured work.
    result.copy(
      elapsedNanos = math.max(1L, result.elapsedNanos),
      allInvocations = result.invocations + extraInvocations
    )

  end measure

end AsyncLoops
