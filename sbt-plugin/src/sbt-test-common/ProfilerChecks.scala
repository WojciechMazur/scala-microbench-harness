import sbt.{*, given}
import sbt.Keys.*

/** Known-answer checks of the profilers, against upstream JMH on the JVM. */
object ProfilerChecks:
  val verifyGcProfiler = taskKey[Unit]("Check -prof gc results against known allocations and upstream JMH")
  val verifyMempoolProfiler = taskKey[Unit]("Check -prof mempool against a known retained footprint")
  val verifyPausesProfiler = taskKey[Unit]("Check -prof pauses against collections and sleeping benchmarks")
  val verifyCompProfiler = taskKey[Unit]("Check -prof comp against compilations and a known deoptimization")
  val verifyStackProfiler = taskKey[Unit]("Check -prof stack against a known split of the work")
  val verifyPerfNormProfiler = taskKey[Unit]("Check -prof perfnorm against the time and steps per operation")
  val verifyPerfasmProfiler = taskKey[Unit]("Check -prof perfasm against a known split of the work")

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

  /** Platforms whose profiler results are checked. */
  private val platforms = FixtureBuild.selectedPlatforms.filter(Set("jvm", "native", "js", "wasm"))

  /** Reads one result file, keeps it for CI and logs its metrics. */
  private def load(kind: String, platform: String, file: File, log: Logger): Vector[Run] =
    val runs = read(file)
    IO.copyFile(file, evidence / s"$kind-$platform.json")
    show(platform, runs, log)
    runs

  /** Checks the peak memory use with 2^20 retained objects less without them. */
  private def checkFootprint(platform: String, runs: Vector[Run], log: Logger): Unit =
    def used(count: String) = runs
      .find(_.params.get("count").contains(count))
      .flatMap(_.score("mempool.total.used"))
      .getOrElse(sys.error(s"[$platform] no mempool.total.used for count=$count"))
    val kib = used("1048576") - used("0")
    log.info(f"[$platform] retained 2^20 objects: $kib%.0f KiB")
    // JVM: 16-byte objects and a 4 MiB array of compressed references; elsewhere at least 8 MiB of references.
    val (min, max) = if platform.endsWith("jvm") then (16384, 28672) else (8192, 65536)
    assert(kib >= min && kib <= max, s"[$platform] footprint $kib KiB")

  /** Checks at least one pause per collection, and few short pauses while sleeping; 3 iterations of 500 ms are
    * measured. As in JMH, the threshold is the largest oversleep seen while calibrating, so after a quiet calibration
    * shorter stops count too: 1.8 pauses per collection on CI.
    */
  private def checkPauses(platform: String, runs: Vector[Run], log: Logger): Unit =
    def find(name: String) = runs.find(_.name == name).getOrElse(sys.error(s"[$platform] no $name"))
    val collect = find("Pauses.collect")
    val count = collect.score("pauses.count").getOrElse(sys.error(s"[$platform] no pauses.count"))
    val collections = 1500.0 / collect.primary
    log.info(f"[$platform] Pauses.collect: $count%.0f pauses in $collections%.0f collections")
    assert(count >= collections * 0.5 && count <= collections * 3, s"[$platform] $count pauses")
    val quiet = find("Pauses.sleep").score("pauses").filterNot(_.isNaN).getOrElse(0.0)
    assert(quiet < collect.score("pauses").get / 4, s"[$platform] sleeping paused for $quiet ms")

  /** JIT compilation time, as upstream JMH reports it. */
  private def checkJitTime(platform: String, runs: Vector[Run]): Unit =
    runs.foreach { run =>
      assert(run.score("compiler.time.total").exists(_ > 0), s"[$platform] ${run.key}: no compilation time")
      assert(
        run.metrics.get("compiler.time.profiled").exists(_._2 == "ms"),
        s"[$platform] ${run.key}: no profiled time"
      )
    }

  /** V8 deoptimizes the call when a second class appears, and optimizes it again. */
  private def checkDeopts(runs: Vector[Run], log: Logger): Unit =
    def score(name: String, label: String) =
      runs.find(_.name == name).flatMap(_.score(label)).getOrElse(sys.error(s"[js] no $label for $name"))
    def compare(label: String) = (score("DeoptsUnstable.area", label), score("DeoptsStable.area", label))
    // The harness itself deoptimizes a few times in every fork, so only the recompilations tell the two apart.
    val (unstable, stable) = compare("compiler.deopts")
    val (recompiled, compiled) = compare("compiler.compilations")
    log.info(s"[js] measurement: unstable $unstable deopts, $recompiled compilations; stable $stable, $compiled")
    assert(unstable >= 1, s"[js] unstable benchmark did not deoptimize")
    assert(recompiled > compiled, s"[js] no recompilation after the deoptimization: $recompiled, $compiled")

  /** Share of `hotSpot` among the RUNNABLE top frames in `hotSpot` and `coldSpot`, from the text report. */
  private def hotShare(platform: String, report: String): Double =
    val section = report.linesIterator
      .dropWhile(!_.contains("[Thread state: RUNNABLE]"))
      .drop(1)
      .takeWhile(_.trim.nonEmpty)
      .toVector
    val Line = raw"\s*([0-9.]+)%\s+([0-9.]+)%\s+(.*)".r
    val shares = section.collect { case Line(_, share, frame) => frame -> share.toDouble }
    // Minified Scala.js names leave only the source position, inside the method's body.
    val source = IO.readLines(FixtureBuild.fixtures / "profilers/ProfilerBenchmarks.scala")
    def body(method: String): Range =
      val start = source.indexWhere(_.contains(s"def $method(")) + 1
      start to start + source.drop(start).indexWhere(_.trim.isEmpty)
    def share(method: String) = shares.filter { (frame, _) =>
      frame.contains(method) || body(method).exists(line => frame.contains(s"ProfilerBenchmarks.scala:$line)"))
    }.map(_._2).sum
    val (hot, cold) = (share("hotSpot"), share("coldSpot"))
    assert(hot + cold > 0, s"[$platform] neither method sampled:\n${section.mkString("\n")}")
    hot / (hot + cold)

  /** CPU time per operation close to the measured time on one thread, and at least one instruction per step when the
    * machine counts instructions, which virtual machines may not.
    */
  private def checkPerfNorm(platform: String, runs: Vector[Run], log: Logger): Unit =
    val spin = runs.find(_.name == "Spin.spin").getOrElse(sys.error(s"[$platform] no Spin.spin"))
    val clock = spin.score("task-clock").getOrElse(sys.error(s"[$platform] no task-clock"))
    log.info(f"[$platform] task-clock $clock%.3f ms/op, measured ${spin.primary}%.3f ms/op")
    // JIT compilers and collectors add CPU time on other threads.
    assert(clock > spin.primary * 0.8 && clock < spin.primary * 2, s"[$platform] task-clock $clock ms/op")
    spin.score("instructions").orElse(spin.score("instructions:u")).foreach { instructions =>
      log.info(f"[$platform] $instructions%.0f instructions/op for 2^20 steps")
      assert(instructions >= (1 << 20), s"[$platform] $instructions instructions/op")
    }

  /** `hotSpot`'s share of the samples in `hotSpot` and `coldSpot`, and its sampled square root instruction. */
  private def checkPerfasm(platform: String, report: String, log: Logger): Unit =
    val Function = raw"\s*([0-9.]+)%\s+(\S+)\s*".r
    val functions = report.linesIterator
      .dropWhile(!_.contains("[Hottest functions]"))
      .drop(1)
      .collect { case Function(share, name) => name -> share.toDouble }
      .toMap
    def share(method: String) = functions.collect { case (name, s) if name.endsWith("Stacks." + method) => s }.sum
    val (hot, cold) = (share("hotSpot"), share("coldSpot"))
    assert(hot + cold > 0, s"[$platform] neither method sampled:\n$report")
    log.info(f"[$platform] perfasm hotSpot: ${hot * 100 / (hot + cold)}%.1f%% of hotSpot and coldSpot, 90%% expected")
    assert(hot / (hot + cold) > 0.75 && hot / (hot + cold) < 0.98, s"[$platform] hotSpot $hot%, coldSpot $cold%")
    val region = report.linesIterator
      .dropWhile(line => !line.contains("Stacks.hotSpot") || !line.contains("%"))
      .takeWhile(!_.startsWith("....["))
      .toVector
    val sampledSqrt = region.exists(line => line.contains("sqrt") && line.trim.headOption.exists(_.isDigit))
    assert(sampledSqrt, s"[$platform] no sampled square root in hotSpot:\n${region.mkString("\n")}")

  val rootSettings: Seq[Setting[?]] = Seq(
    verifyPerfasmProfiler := Def.uncached {
      val root = baseDirectory.value
      val log = streams.value.log
      for platform <- platforms.filter(Set("native")) do
        val file = root / "run" / platform / "perfasm.txt"
        IO.copyFile(file, evidence / s"perfasm-$platform.txt")
        checkPerfasm(platform, IO.read(file), log)
    },
    verifyPerfNormProfiler := Def.uncached {
      val root = baseDirectory.value
      val log = streams.value.log
      // Upstream JMH 1.37 probes perf with its default metrics, which fail where the PMU lacks topdown events, as on
      // CI's virtual machines; SMH's JVM harness is checked instead.
      val files = platforms.filter(Set("native")).map(p => p -> root / "run" / p / "perfnorm.json") ++
        Option.when(platforms.contains("jvm"))("smh-jvm" -> smhResult(root, "perfnorm.json"))
      for (platform, file) <- files do checkPerfNorm(platform, load("perfnorm", platform, file, log), log)
    },
    verifyStackProfiler := Def.uncached {
      val root = baseDirectory.value
      val log = streams.value.log
      // Upstream JMH prints its stack profile on the console only; SMH also writes it into the text report.
      val reports = platforms.filter(Set("native", "js")).map(p => p -> root / "run" / p / "stack.txt") ++
        Option.when(platforms.contains("jvm"))("smh-jvm" -> smhResult(root, "stack.txt"))
      for (platform, file) <- reports do
        val report = IO.read(file)
        IO.copyFile(file, evidence / s"stack-$platform.txt")
        val share = hotShare(platform, report)
        log.info(f"[$platform] hotSpot: ${share * 100}%.1f%% of hotSpot and coldSpot samples, 90%% expected")
        assert(share > 0.75 && share < 0.98, s"[$platform] hotSpot share $share:\n$report")
    },
    verifyCompProfiler := Def.uncached {
      val root = baseDirectory.value
      val log = streams.value.log
      if platforms.contains("jvm") then
        checkJitTime("jvm", load("comp", "jvm", root / "run" / "jvm" / "comp.json", log))
        checkJitTime("smh-jvm", load("comp", "smh-jvm", smhResult(root, "comp.json"), log))
      if platforms.contains("js") then checkDeopts(load("comp", "js", root / "run" / "js" / "comp.json", log), log)
    },
    verifyPausesProfiler := Def.uncached {
      val root = baseDirectory.value
      val log = streams.value.log
      val profiled = platforms.filter(Set("jvm", "native"))
      val files = profiled.map(p => p -> root / "run" / p / "pauses.json") ++
        Option.when(profiled.contains("jvm"))("smh-jvm" -> smhResult(root, "pauses.json"))
      for (platform, file) <- files do checkPauses(platform, load("pauses", platform, file, log), log)
    },
    verifyMempoolProfiler := Def.uncached {
      val root = baseDirectory.value
      val log = streams.value.log
      val files = platforms.map(p => p -> root / "run" / p / "mempool.json") ++
        Option.when(platforms.contains("jvm"))("smh-jvm" -> smhResult(root, "mempool.json"))
      for (platform, file) <- files do checkFootprint(platform, load("mempool", platform, file, log), log)
    },
    verifyGcProfiler := Def.uncached {
      val root = baseDirectory.value
      val log = streams.value.log
      def verify(platform: String, gcFile: File, churnFile: File): Vector[Run] =
        val gc = load("gc", platform, gcFile, log)
        checkPlatform(platform, gc, load("churn", platform, churnFile, log))
        gc
      val gcRuns = platforms.map { platform =>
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
