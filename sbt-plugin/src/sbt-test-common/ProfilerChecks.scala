import sbt.{*, given}
import sbt.Keys.*

/** Known-answer checks of the profilers, against upstream JMH on the JVM. */
object ProfilerChecks:
  val verifyGcProfiler = taskKey[Unit]("Check -prof gc results against known allocations and upstream JMH")
  val verifyMempoolProfiler = taskKey[Unit]("Check -prof mempool against a known retained footprint")

  /** One benchmark, with its parameters, and its secondary metrics: label -> (score, unit). */
  final case class Run(
      name: String,
      params: Map[String, String],
      metrics: Map[String, (Double, String)],
      primary: Double = Double.NaN
  ):
    def key: String = name + params.toVector.sorted.map { case (k, v) => s"[$k=$v]" }.mkString
    def score(label: String): Option[Double] = metrics.get(label).map(_._1)
    def norm: Option[Double] = score("gc.alloc.rate.norm")

  def read(file: File): Vector[Run] =
    assert(file.isFile, s"Missing results: $file")
    ujson.read(IO.read(file)).arr.toVector.map { run =>
      def number(value: ujson.Value): Double = value match
        case ujson.Str("NaN") => Double.NaN
        case other            => other.num
      Run(
        run("benchmark").str.split('.').takeRight(2).mkString("."),
        run.obj.get("params").fold(Map.empty[String, String])(_.obj.map { case (k, v) => k -> v.str }.toMap),
        run("secondaryMetrics").obj.map { case (label, metric) =>
          label -> (number(metric("score")) -> metric("scoreUnit").str)
        }.toMap,
        number(run("primaryMetric")("score"))
      )
    }

  /** Where results and reports are kept for CI artifacts. */
  private def evidence: File =
    val directory = FixtureBuild.evidence / "profilers"
    IO.createDirectory(directory)
    directory

  /** SMH's JVM result; its location depends on the sbt version. */
  private def smhResult(root: File, name: String): File =
    Seq(root / "smh" / name, root / name).find(_.isFile).getOrElse(sys.error(s"Missing SMH JVM $name"))

  private def show(platform: String, runs: Vector[Run], log: Logger): Unit =
    runs.foreach(run => log.info(s"[$platform] ${run.key}: ${run.metrics.toVector.sorted.mkString(", ")}"))

  /** Results of one platform: allocation-free benchmarks, fixed-size arrays and a collecting benchmark. */
  private def checkPlatform(platform: String, gc: Vector[Run], churn: Vector[Run]): Unit =
    gc.foreach { run =>
      assert(run.metrics.contains("gc.count"), s"[$platform] ${run.key}: no gc.count")
      assert(run.metrics("gc.count")._2 == "counts", s"[$platform] ${run.key}: gc.count unit")
      assert(run.metrics.get("gc.alloc.rate").exists(_._2 == "MB/sec"), s"[$platform] ${run.key}: no gc.alloc.rate")
    }
    gc.filter(_.name.startsWith("AllocationFree.")).foreach { run =>
      // JMH omits the normalized rate of an iteration that allocated nothing. On Node.js, the host and the harness
      // allocate a little during each iteration, which slower machines spread over fewer operations.
      val norm = run.norm.getOrElse(0.0)
      val limit = if platform == "js" || platform == "wasm" then 8.0 else 0.5
      assert(norm < limit, s"[$platform] ${run.key}: allocation-free benchmark allocated $norm B/op")
    }
    // Node.js keeps byte array contents outside the V8 heap, which V8 does not count.
    gc.filter(run => run.name == "AllocationBytes.bytes" && platform != "js").foreach { run =>
      val size = run.params("size").toInt
      val norm = run.norm.getOrElse(sys.error(s"[$platform] ${run.key}: no gc.alloc.rate.norm"))
      assert(norm >= size && norm <= size + 64, s"[$platform] ${run.key}: $norm B/op for a $size-byte array")
      assert(run.metrics("gc.alloc.rate.norm")._2 == "B/op")
    }
    // Four bytes per element with compressed references, eight without.
    gc.filter(_.name == "AllocationBytes.references").foreach { run =>
      val size = run.params("size").toInt
      val norm = run.norm.getOrElse(sys.error(s"[$platform] ${run.key}: no gc.alloc.rate.norm"))
      assert(
        norm >= 4 * size && norm <= 8 * size + 256,
        s"[$platform] ${run.key}: $norm B/op for $size references"
      )
    }
    val collecting = churn.find(_.name == "AllocationChurn.churn").getOrElse(sys.error(s"[$platform] no churn"))
    assert(collecting.score("gc.count").exists(_ > 0), s"[$platform] 1 MiB per operation did not collect")
    assert(collecting.metrics.get("gc.time").forall(_._2 == "ms"), s"[$platform] gc.time unit")
    val norm = collecting.norm.getOrElse(sys.error(s"[$platform] churn: no gc.alloc.rate.norm"))
    assert(norm >= (1 << 19) && norm <= (1 << 20) * 1.02, s"[$platform] churn: $norm B/op for 2^17 references")

  end checkPlatform

  /** Peak use of `pool` with 2^20 retained objects less without them, in KiB. */
  private def footprint(platform: String, file: File, pool: String, log: Logger): Double =
    val runs = read(file)
    IO.copyFile(file, evidence / s"mempool-$platform.json")
    show(platform, runs, log)
    assert(runs.forall(_.metrics.get("mempool.total.used").exists(_._2 == "KiB")), s"[$platform] unit")
    def used(name: String) =
      runs.find(_.name == name).flatMap(_.score(pool)).getOrElse(sys.error(s"[$platform] no $pool for $name"))
    used("FootprintLarge.touch") - used("FootprintSmall.touch")

  val rootSettings: Seq[Setting[?]] = Seq(
    verifyMempoolProfiler := Def.uncached {
      val root = baseDirectory.value
      val log = streams.value.log
      FixtureBuild.selectedPlatforms.filter(Set("jvm", "native", "js", "wasm")).foreach { platform =>
        val file = root / "run" / platform / "mempool.json"
        val kib =
          if platform == "jvm" then
            // 16-byte objects and a 4 MiB array with compressed references, in G1's old generation.
            val pool = "mempool.G1 Old Gen.used"
            val jmh = footprint("jmh", file, pool, log)
            val smh = footprint("smh-jvm", smhResult(root, "mempool.json"), pool, log)
            for (who, value) <- Vector("jmh" -> jmh, "smh-jvm" -> smh) do
              assert(value >= 16384 && value <= 28672, s"[$who] footprint $value KiB")
            smh
          else
            // At least the 8 MiB array of 8-byte references.
            val value = footprint(platform, file, "mempool.total.used", log)
            assert(value >= 8192 && value <= 65536, s"[$platform] footprint $value KiB")
            value
        log.info(f"[$platform] retained 2^20 objects: $kib%.0f KiB")
      }
    },
    verifyGcProfiler := Def.uncached {
      val root = baseDirectory.value
      val log = streams.value.log
      def verify(platform: String, gcFile: File, churnFile: File): Vector[Run] =
        val gc = read(gcFile)
        val churn = read(churnFile)
        IO.copyFile(gcFile, evidence / s"gc-$platform.json")
        IO.copyFile(churnFile, evidence / s"churn-$platform.json")
        show(platform, gc ++ churn, log)
        checkPlatform(platform, gc, churn)
        gc
      val gcRuns = FixtureBuild.selectedPlatforms.filter(Set("jvm", "native", "js", "wasm")).map { platform =>
        val directory = root / "run" / platform
        platform -> verify(platform, directory / "gc.json", directory / "churn.json")
      }.toMap
      gcRuns.get("jvm").foreach { jmh =>
        // SMH's own JVM harness against upstream JMH, benchmark by benchmark.
        val smh = verify("smh-jvm", smhResult(root, "gc.json"), smhResult(root, "churn.json"))
        assert(jmh.map(_.key).sorted == smh.map(_.key).sorted, "SMH and JMH ran different benchmarks")
        jmh.foreach { reference =>
          val run = smh.find(_.key == reference.key).get
          val expected = reference.norm.getOrElse(0.0)
          val actual = run.norm.getOrElse(0.0)
          log.info(f"[smh-jvm] ${run.key}: gc.alloc.rate.norm $actual%.4f B/op, upstream JMH $expected%.4f B/op")
          assert(
            math.abs(actual - expected) <= math.max(1.0, expected * 0.01),
            s"${run.key}: SMH $actual B/op, upstream JMH $expected B/op"
          )
        }
      }
    }
  )

end ProfilerChecks
