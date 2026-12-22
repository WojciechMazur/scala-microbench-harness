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
package microbench

import scala.concurrent.{ExecutionContext, Future}
import scala.util.{Failure, Success}

/** Marks a `@Benchmark` method whose result completes asynchronously: one operation lasts from the call until the
  * result completes, rather than until the method returns.
  *
  * The result type needs an [[AsyncResult]] instance: built in for `Future` (and `CompletionStage` on the JVM,
  * `js.Promise` on Scala.js), or a `given` declared in the benchmark class, inherited by it or declared in its
  * companion object. Upstream JMH cannot await results, so these benchmarks do not run under `Jmh/run` on the JVM.
  */
final class AsyncBenchmark extends scala.annotation.StaticAnnotation

/** How the harness awaits the result of an [[AsyncBenchmark]].
  *
  * `subscribe` starts a lazy effect (an `IO` or a `ZIO`) or observes an eager one (a `Future`), and calls exactly
  * one method of `completion` once, from any thread. It may call it before returning.
  */
trait AsyncResult[-R]:
  def subscribe(result: R, completion: AsyncCompletion): Unit

/** The harness's continuation of one invocation. */
abstract class AsyncCompletion:
  /** The result completed with `value`, which the harness consumes as a `Blackhole` would. */
  def succeed(value: Any): Unit

  /** The result failed: the benchmark failed with `error`, as if it had thrown it. */
  def fail(error: Throwable): Unit

object AsyncResult extends AsyncResultInstances:

  /** A completed `Future` completes the invocation at once; otherwise its completing thread does. */
  given future: AsyncResult[Future[Any]] with

    def subscribe(result: Future[Any], completion: AsyncCompletion): Unit = result.value match
      case Some(Success(value)) => completion.succeed(value)
      case Some(Failure(error)) => completion.fail(error)
      case None                 =>
        result.onComplete {
          case Success(value) => completion.succeed(value)
          case Failure(error) => completion.fail(error)
        }(using ExecutionContext.parasitic)
