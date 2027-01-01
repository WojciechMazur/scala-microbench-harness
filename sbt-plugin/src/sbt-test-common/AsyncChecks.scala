import sbt.{*, given}
import sbt.Keys.*

/** Known answers of `@AsyncBenchmark` results. */
object AsyncChecks:
  val verifyAsync = taskKey[Unit]("Check that asynchronous benchmarks are measured until their results complete")
  val verifyAsyncModes = taskKey[Unit]("Check every mode of an asynchronous benchmark with invocation fixtures")

  /** Benchmark name -> mode -> (score, unit). */
  private def read(file: File): Map[String, Map[String, (Double, String)]] =
    assert(file.isFile, s"Missing results: $file")
    ujson
      .read(IO.read(file))
      .arr
      .toVector
      .map { run =>
        val metric = run("primaryMetric")
        (run("benchmark").str.split('.').takeRight(2).mkString("."), run("mode").str, metric)
      }
      .groupBy(_._1)
      .map { case (name, runs) =>
        name -> runs.map { case (_, mode, metric) => mode -> (metric("score").num -> metric("scoreUnit").str) }.toMap
      }

  /** Results of a forked JVM are written to its working directory, which depends on the sbt version. */
  private def result(directory: File, name: String): File =
    Seq(directory / name, directory.getParentFile / name).find(_.isFile).getOrElse(directory / name)

  def settings(directory: SettingKey[File]): Seq[Setting[?]] = Seq(
    verifyAsync := {
      val runs = read(result(directory.value, "async.json"))
      val log = streams.value.log
      runs.foreach((name, modes) => log.info(s"$name: $modes"))
      def avgt(name: String): Double =
        val (score, unit) = runs.getOrElse(name, sys.error(s"Missing $name"))("avgt")
        assert(unit == "ms/op", s"$name: $unit")
        assert(score > 0 && !score.isNaN, s"$name: $score")
        score
      // Completing two milliseconds later takes at least 2 ms/op, timer slack aside.
      (Seq("FutureBenchmarks.delayed") ++ runs.keySet.filter(_ == "PromiseBenchmarks.delayed")).foreach { name =>
        val score = avgt(name)
        assert(score >= 1.9 && score < 50, s"$name: $score ms/op does not await a 2 ms result")
      }
      Seq("FutureBenchmarks.completed", "FutureBenchmarks.chained").foreach { name =>
        val score = avgt(name)
        assert(score < 1, s"$name: $score ms/op")
      }
    },
    verifyAsyncModes := {
      val runs = read(result(directory.value, "modes.json"))
      val modes = runs.getOrElse("ModeBenchmarks.modes", sys.error("Missing ModeBenchmarks.modes"))
      streams.value.log.info(s"ModeBenchmarks.modes: $modes")
      assert(modes.keySet == Set("thrpt", "avgt", "sample", "ss"), modes.keySet.toString)
      // Each operation waits for a 1 ms timer: at most 1000 ops/s, at least 1 ms/op.
      val (throughput, _) = modes("thrpt")
      assert(throughput > 0 && throughput <= 1050, s"thrpt: $throughput ops/s")
      Seq("avgt", "sample", "ss").foreach { mode =>
        val (score, unit) = modes(mode)
        val millis = unit match
          case "s/op"  => score * 1e3
          case "ms/op" => score
          case "us/op" => score / 1e3
          case "ns/op" => score / 1e6
          case other   => sys.error(s"$mode: unit $other")
        assert(millis >= 0.95, s"$mode: $millis ms/op does not await a 1 ms result")
      }
    }
  )

end AsyncChecks
