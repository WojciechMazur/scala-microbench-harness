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

import scala.util.{Failure, Success, Try}

/** [[WarmupRequest.execute]] for forks whose bulk warmups or trial measure an `@AsyncBenchmark`. */
private[runtime] object AsyncWarmups:

  def execute(
      requests: Vector[WarmupRequest],
      progress: (Int, Long) => Unit,
      failOnError: Boolean,
      observer: RunObserver
  )(done: Try[Unit] => Unit): Unit =
    val caller = BenchmarkOutput.scope()
    def step(action: Int): Unit =
      if action == requests.size then done(Success(()))
      else
        val request = requests(action)
        val c = request.configuration
        if c.warmupIterations <= 0 then step(action + 1)
        else
          println(s"# Bulk warmup ${request.suite} [${request.mode.shortLabel()}]")
          progress(-1, ForkProgress.budget(c.warmupNanos, c.timeoutNanos))
          val suite = Platform.loadSuite(request.suite)
          val descriptor = Descriptor.of(request.index, suite.metadata()(request.index), Some(request.mode))
          val configuration = WarmupRequest.configuration(c)
          Execution.trialAsync(
            suite,
            descriptor,
            request.mode,
            configuration,
            request.parameters,
            progress,
            observer = observer.warmup(action, descriptor, request.mode, configuration, request.parameters)
          ) { result =>
            caller {
              result match
                case Success(_)     => step(action + 1)
                case Failure(error) =>
                  if !ForkOutputFailure.failed then
                    Console.err.println(s"# FAILED bulk warmup ${request.suite}: ${error.getMessage}")
                  if BenchmarkRunner.mustPropagate(error, failOnError) then done(Failure(error))
                  else step(action + 1)
            }
          }
    try step(0)
    catch case error: Throwable => done(Failure(error))

  end execute

end AsyncWarmups
