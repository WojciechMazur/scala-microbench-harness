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
import scala.util.{Failure, Success}

import org.openjdk.jmh.annotations.Mode

object Main:

  /** Entry point of a benchmark project, called by its generated main class. */
  def run(args: Array[String], suites: Seq[(String, Suite)], buildInfo: Seq[(String, String)]): Unit =
    if !NodeHostLauncher.hostPresent then NodeHostLauncher.relaunch()
    Registry.install(suites, buildInfo)
    // Host-side tooling, such as preloaded observers, reads the build from the host object.
    Registry.buildInfo.foreach((key, value) => Host.metadata(key) = value)
    main(args)

  def main(args: Array[String]): Unit =
    try
      val arguments = Host.arguments.toArray
      if arguments.headOption.contains(ForkProgress.WorkerFlag) then
        require(arguments.length == 2, "Invalid JS worker request")
        val request = Host.parse(arguments(1))
        val stdio = request.stdio.asInstanceOf[js.UndefOr[Boolean]].getOrElse(false)
        if isAsync(request) then
          if stdio then
            val framework = Platform.workerStream(3)
            try
              BenchmarkOutput.workerAsync(
                Platform.workerStream(1),
                Platform.workerStream(2),
                BenchmarkOutput.Streams(framework, framework)
              )(release =>
                asyncWorker(
                  request,
                  () =>
                    release(); framework.close()
                )
              )
            catch
              case error: Throwable =>
                framework.close(); throw error
          else asyncWorker(request, () => ())
        else if stdio then
          val framework = Platform.workerStream(3)
          try
            BenchmarkOutput.worker(
              Platform.workerStream(1),
              Platform.workerStream(2),
              BenchmarkOutput.Streams(framework, framework)
            )(worker(request))
          finally framework.close()
        else worker(request)
      else BenchmarkRunner.run(Options.parse(arguments))
      end if
    catch case t: Throwable => fatal(t)

  private def fatal(t: Throwable): Unit =
    if ForkOutputFailure.failed then Host.exit(1)
    System.err.println(s"Scala.js benchmark failed: ${t.getMessage}")
    t.printStackTrace()
    Host.exit(1)

  /** Whether the fork's trial or one of its bulk warmups measures an `@AsyncBenchmark`. */
  private def isAsync(request: js.Dynamic): Boolean =
    def async(suite: js.Dynamic, index: js.Dynamic): Boolean =
      Registry.suite(suite.asInstanceOf[String]).exists(_.metadata()(index.asInstanceOf[Int]).async)
    async(request.suite, request.index) ||
    request.warmups.asInstanceOf[js.Array[js.Dynamic]].exists(warmup => async(warmup.suite, warmup.index))

  /** What a fork request asks for, parsed in the reporting console. */
  final private class WorkerRequest(request: js.Dynamic):
    val suite: Suite = BenchmarkOutput.user(Platform.loadSuite(request.suite.asInstanceOf[String]))
    val index: Int = request.index.asInstanceOf[Int]
    val mode: Mode = Mode.valueOf(request.mode.asInstanceOf[String])
    val descriptor: Descriptor = Descriptor.of(index, suite.metadata()(index), Some(mode))
    val options: Options = Options(overrides = request.overrides.asInstanceOf[js.Dictionary[String]].toMap)
    val parameters: Map[String, String] = request.parameters.asInstanceOf[js.Dictionary[String]].toMap
    private var sequence = 0L

    val progress: (Int, Long) => Unit = (_, budget) =>
      Host.progress(ForkProgress.message(sequence, math.max(1L, budget)))
      sequence += 1

    val warmups: Vector[WarmupRequest] = request.warmups.asInstanceOf[js.Array[js.Dynamic]].toVector.map { warmup =>
      val name = warmup.suite.asInstanceOf[String]
      val suite = BenchmarkOutput.user(Platform.loadSuite(name))
      val index = warmup.index.asInstanceOf[Int]
      val mode = Mode.valueOf(warmup.mode.asInstanceOf[String])
      val descriptor = Descriptor.of(index, suite.metadata()(index), Some(mode))
      val config = Options(overrides = warmup.overrides.asInstanceOf[js.Dictionary[String]].toMap)
        .configuration(descriptor.configuration)
      WarmupRequest(name, index, mode, config, warmup.parameters.asInstanceOf[js.Dictionary[String]].toMap)
    }

    val failOnError: Boolean = request.failOnError.asInstanceOf[js.UndefOr[Boolean]].getOrElse(true)

    val observer: RunObserver =
      if !request.events.asInstanceOf[js.UndefOr[Boolean]].getOrElse(false) then
        RunObserver.Disabled
      else new ForkEvents.Recorder((sequence, text) => Host.event(sequence, text))

    // Read after the bulk warmups, as invalid options fail the trial rather than the warmups.
    lazy val config: Configuration = options.configuration(descriptor.configuration)

  end WorkerRequest

  /** [[worker]] for forks that measure an `@AsyncBenchmark`: bulk warmups and the trial run on the event loop, and
    * `release` is called once the result is complete.
    */
  private def asyncWorker(request: js.Dynamic, release: () => Unit): Unit =
    val r = new WorkerRequest(request)
    import r.*
    val caller = BenchmarkOutput.scope()
    def end(): Unit =
      try
        observer.flush(); observer.close()
      finally release()
    def failed(error: Throwable): Unit =
      try end()
      finally fatal(error)
    def trial(): Unit =
      progress(-1, ForkProgress.budget(math.max(config.warmupNanos, config.measurementNanos), config.timeoutNanos))
      Execution.trialAsync(
        suite,
        descriptor,
        mode,
        config,
        parameters,
        progress,
        retainCompletedOnFailure = true,
        observer = observer.trial(descriptor, mode, config, parameters)
      ) { result =>
        caller {
          result match
            case Success(results)                     => Host.complete(Platform.encode(results)); end()
            case Failure(error: TrialObserverFailure) => failed(error)
            case Failure(error)                       =>
              error.printStackTrace(Console.err)
              Host.complete(Platform.encodeFailure(error))
              end()
        }
      }
    try AsyncWarmups.execute(warmups, progress, failOnError, observer)(_.fold(failed, _ => caller(trial())))
    catch case error: Throwable => failed(error)

  end asyncWorker

  private def worker(request: js.Dynamic): Unit =
    val r = new WorkerRequest(request)
    import r.*
    try
      WarmupRequest.execute(warmups, progress, failOnError, observer)
      progress(-1, ForkProgress.budget(math.max(config.warmupNanos, config.measurementNanos), config.timeoutNanos))
      val results = try
        Execution.trial(
          suite,
          descriptor,
          mode,
          config,
          parameters,
          progress,
          retainCompletedOnFailure = true,
          observer = observer.trial(descriptor, mode, config, parameters)
        )
      catch
        case error: TrialObserverFailure => throw error
        case error: Throwable            =>
          error.printStackTrace(Console.err)
          Host.complete(Platform.encodeFailure(error))
          return
      Host.complete(Platform.encode(results))
    finally
      observer.flush(); observer.close()

end Main
