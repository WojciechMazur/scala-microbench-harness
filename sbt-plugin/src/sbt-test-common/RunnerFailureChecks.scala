import java.util.concurrent.TimeUnit

import scala.jdk.CollectionConverters.*

import pl.project13.scala.sbt.JmhPlugin.JmhKeys.*
import sbt.{*, given}
import sbt.Keys.*

object RunnerFailureChecks:
  val verifyRunnerFailures = taskKey[Unit]("Compare embedded and bulk warmup failures with upstream")

  def settings(backend: String): Seq[Setting[?]] = Seq(
    verifyRunnerFailures := Def.uncached {
      val directory = baseDirectory.value
      val command = FixtureBuild.benchmarkCommand(backend).value
      val evidence = FixtureBuild.evidence / "runner-failures" / backend
      IO.delete(evidence); IO.createDirectory(evidence)
      var observations = Vector.empty[ujson.Value]
      def run(id: String, args: Vector[String]): Unit =
        val report = evidence / (id + ".json")
        val log = evidence / (id + ".log")
        val child = new ProcessBuilder(
          (command ++ args ++ Vector("-t", "1", "-to", "2s", "-rf", "json", "-rff", report.getAbsolutePath)).asJava
        )
          .directory(directory)
          .redirectErrorStream(true)
          .redirectOutput(log)
          .start()
        var children = Vector.empty[ProcessHandle]
        val start = System.nanoTime()
        try
          while child.isAlive && System.nanoTime() - start < TimeUnit.SECONDS.toNanos(20) do
            children = (children ++ child.toHandle.descendants().iterator().asScala).distinct
            child.waitFor(10, TimeUnit.MILLISECONDS)
          assert(!child.isAlive, id + ": watchdog expired")
          assert(children.forall(!_.isAlive), id + ": surviving child")
          val results = FixtureBuild.results(report)
          val text = IO.read(log)
          assert(
            text.contains(if id.startsWith("bulk") then "warmup failure:" else "embedded failure:"),
            id + ": missing primary cause"
          )
          observations :+= ujson.Obj(
            "case" -> id,
            "exit" -> child.exitValue(),
            "results" -> ujson.Arr.from(
              results.map(row =>
                ujson.Obj(
                  "benchmark" -> row("benchmark").str,
                  "populations" -> ujson.Arr.from(row("primaryMetric")("rawData").arr.map(_.arr.size))
                )
              )
            ),
            "recovery" -> text.contains("EMBEDDED_RECOVERY"),
            "measured" -> text.contains("BULK_MEASUREMENT_OK")
          )
        finally
          children.filter(_.isAlive).foreach(_.destroyForcibly())
          if child.isAlive then child.destroyForcibly()
          child.waitFor(2, TimeUnit.SECONDS)
        end try
      end run
      for stage <- Vector("setup", "work", "teardown", "trial"); iteration <- Vector(1, 2); foe <- Vector(false, true)
      do
        run(
          s"embedded-$stage-$iteration-$foe",
          Vector(
            "(EmbeddedFailureBenchmark|ZEmbeddedRecoveryBenchmark)",
            "-p",
            "failure=" + stage,
            "-p",
            "failIteration=" + iteration,
            "-f",
            "0",
            "-wi",
            "0",
            "-i",
            "2",
            "-foe",
            foe.toString
          )
        )
      for
        mode <- Vector("INDI", "BULK", "BULK_INDI"); stage <- Vector("setup", "work", "teardown");
        forks <- Vector(0, 1); foe <- Vector(false, true)
      do
        run(
          s"bulk-$mode-$stage-$forks-$foe",
          Vector(
            "BulkFailureMeasuredBenchmark",
            "-wmb",
            "Warmup" + stage.capitalize + "FailureBenchmark",
            "-wm",
            mode,
            "-wi",
            "1",
            "-i",
            "1",
            "-f",
            forks.toString,
            "-foe",
            foe.toString
          )
        )
      IO.write(evidence / "observations.json", ujson.write(ujson.Arr.from(observations), indent = 2))
      if backend != "jvm" then
        val expected = ujson
          .read(IO.read(evidence.getParentFile / "jvm/observations.json"))
          .arr
          .map(row => row("case").str -> row)
          .toMap
        val differences = observations.filter(row => row != expected(row("case").str))
        IO.write(evidence / "differences.json", ujson.write(ujson.Arr.from(differences), indent = 2))
        assert(differences.isEmpty, ujson.write(ujson.Arr.from(differences), indent = 2))
    }
  )

end RunnerFailureChecks
