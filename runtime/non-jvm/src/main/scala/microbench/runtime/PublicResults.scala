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

import scala.jdk.CollectionConverters.*

import org.openjdk.jmh.annotations.Mode
import org.openjdk.jmh.infra.BenchmarkParams
import org.openjdk.jmh.results.{
  AggregationPolicy,
  IterationResultMetaData,
  MetricResult,
  Result,
  ResultRole,
  ResultSnapshots
}
import org.openjdk.jmh.util.MultisetStatistics

private[runtime] object PublicResults:

  private def metric(run: RunResult, role: ResultRole, label: String, worker: Boolean = false): Result[?] =
    val statistics: org.openjdk.jmh.util.Statistics =
      if run.mode == Mode.SampleTime && run.metricKind.isEmpty then
        val values = new MultisetStatistics
        run.statistics.values.foreach { case (value, count) => values.addValue(value, count) }
        values
      else if worker && run.statistics.values.size == 1 && run.statistics.values.head._2 == 1L then
        new org.openjdk.jmh.util.SingletonStatistics(run.statistics.values.head._1)
      else
        val values = new org.openjdk.jmh.util.ListStatistics
        run.statistics.values.foreach { case (value, count) =>
          var index = 0L
          while index < count do
            values.addValue(value); index += 1
        }
        values
    org.openjdk.jmh.results.StandardResults.metric(
      run.mode,
      role,
      label,
      statistics,
      run.unit,
      run.scalar.fold(
        if worker && run.mode == Mode.Throughput then AggregationPolicy.SUM else AggregationPolicy.AVG
      )(_._1),
      scalar = run.scalar.nonEmpty,
      derivative = run.metricKind == "DERIVATIVE"
    )

  private def secondary(run: RunResult): java.util.Map[String, Result[?]] =
    val result = new java.util.TreeMap[String, Result[?]]
    run.secondaryResults.foreach { case (label, observation) =>
      result.put(label, metric(observation, ResultRole.SECONDARY, label))
    }
    java.util.Collections.unmodifiableMap(result)

  def iteration(
      d: Descriptor,
      mode: Mode,
      c: Configuration,
      parameters: Map[String, String],
      warmup: Boolean,
      result: IterationResult
  ): org.openjdk.jmh.results.IterationResult =
    val params = Infrastructure.benchmark(d, mode, c, parameters)
    val scoring =
      if warmup then
        c.copy(
          measurementBatchSize = c.warmupBatchSize,
          measurementNanos = c.warmupNanos,
          measurementTime = c.warmupTime
        )
      else c
    val converted =
      snapshot(RunResult(d, mode, scoring, parameters, Vector(Vector(result)), ClockCalibration(1, 1)), params, result)
    val value = new org.openjdk.jmh.results.IterationResult(
      params,
      if warmup then params.getWarmup() else params.getMeasurement(),
      converted.getMetadata()
    )
    value.addResults(converted.getRawPrimaryResults())
    value.addResults(converted.getRawSecondaryResults().values())
    value

  private def primary(run: RunResult, worker: Boolean = false): Result[?] =
    metric(run, ResultRole.PRIMARY, run.descriptor.name.split('.').last, worker)

  /** One measured iteration of `run`, with every worker's observations. */
  private def snapshot(
      run: RunResult,
      params: BenchmarkParams,
      iteration: IterationResult
  ): org.openjdk.jmh.results.IterationResult =
    def workerView(worker: RawResult, counters: Vector[CounterDefinition] = Vector.empty): RunResult =
      val score = Execution.aggregate(run.mode, run.configuration, Vector(worker))
      run.copy(
        descriptor = run.descriptor.copy(members = Vector.empty, counters = counters),
        forks = Vector(Vector(IterationResult(score, Vector(worker))))
      )
    val raw = iteration.workers.map(worker => primary(workerView(worker), worker = true))
    val rawSecondary = iteration.workers.zipWithIndex.flatMap { case (worker, index) =>
      val member = Option.when(run.descriptor.members.size > 1) {
        val subgroup = run.descriptor.worker(index, run.configuration.threads).getSubgroupIndex()
        metric(workerView(worker), ResultRole.SECONDARY, run.descriptor.members(subgroup).name, worker = true)
      }
      // Counter observations are worker-local; group/member labels are retained separately.
      val observed =
        run.descriptor.counters.filter(c => worker.auxiliary.exists(v => v.name == c.name && v.kind == c.kind))
      member ++ workerView(worker, observed).auxiliaryResults.map { case (label, value) =>
        metric(value, ResultRole.SECONDARY, label, worker = true)
      }
    }
    def operations(all: Boolean): Long = Execution.operations(
      run.mode,
      run.configuration,
      iteration.workers,
      run.configuration.measurementBatchSize,
      all
    )
    val view = run.copy(forks = Vector(Vector(iteration)))
    ResultSnapshots.iteration(
      params,
      params.getMeasurement(),
      new IterationResultMetaData(operations(true), operations(false)),
      raw.asJava,
      rawSecondary.asJava,
      primary(view),
      secondary(view)
    )

  end snapshot

  def apply(run: RunResult): org.openjdk.jmh.results.RunResult =
    val params = Infrastructure.benchmark(run.descriptor, run.mode, run.configuration, run.parameters)
    val forks = run.forks.map { fork =>
      val iterations = fork.map(snapshot(run, params, _))
      val view = run.copy(forks = Vector(fork))
      val metadata = fork.headOption
        .flatMap(_.trial)
        .map { value =>
          new org.openjdk.jmh.results.BenchmarkResultMetaData(
            value.startMillis,
            value.measurementStartMillis,
            value.stopMillis,
            value.warmupOperations,
            value.measurementOperations
          )
        }
        .orNull
      ResultSnapshots.benchmark(
        params,
        new java.util.ArrayList(iterations.asJava),
        primary(view),
        secondary(view),
        metadata
      )
    }
    ResultSnapshots.run(
      params,
      new java.util.ArrayList(forks.asJava),
      primary(run),
      secondary(run)
    )

  end apply

end PublicResults
