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
package microbench.examples.async

import java.util.concurrent.TimeUnit

import scala.concurrent.{ExecutionContext, Future, Promise}

import microbench.*

/** Known answers for `@AsyncBenchmark`: an operation lasts until its result completes. */
@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MILLISECONDS)
class FutureBenchmarks:
  given ExecutionContext = ExecutionContext.global

  /** Already complete: the cost of the harness and a completed `Future`. */
  @Benchmark @AsyncBenchmark def completed(): Future[Int] = Future.successful(1)

  /** A hop through an execution context and back. */
  @Benchmark @AsyncBenchmark def chained(): Future[Int] = Future(1).flatMap(value => Future(value + 1))

  /** Completes from a timer two milliseconds later: at least 2 ms/op, which returning the `Future` would not take. */
  @Benchmark @AsyncBenchmark def delayed(): Future[Int] = Delay.millis(2)

/** Every mode, with invocation fixtures that must stay outside the in-flight operation. */
@State(Scope.Thread)
class ModeBenchmarks:
  private var inFlight = false
  private var started = 0L
  private var finished = 0L

  @Setup(Level.Invocation) def before(): Unit =
    if inFlight then throw new IllegalStateException("Setup ran while an invocation was in flight")

  @TearDown(Level.Invocation) def after(): Unit =
    if inFlight || finished != started then throw new IllegalStateException("Teardown ran before completion")

  @Benchmark @AsyncBenchmark @BenchmarkMode(Array(Mode.All))
  def modes(): Future[Long] =
    inFlight = true
    started += 1
    Delay.millis(1).map { _ =>
      inFlight = false
      finished += 1
      finished
    }(using ExecutionContext.parasitic)

/** Failures of asynchronous results. */
class FailingBenchmarks:
  @Benchmark @AsyncBenchmark def failed(): Future[Int] = Future.failed(new IllegalStateException("async failure"))

  @Benchmark @AsyncBenchmark def never(): Future[Int] = Promise[Int]().future

/** Upstream JMH runs these on the JVM next to the asynchronous benchmarks it refuses. */
class SyncBenchmarks:
  @Benchmark def plain(): Int = 1
