# Scala MicroBenchmark Harness (SMH)

Run JMH benchmarks written in Scala 3 on the JVM, Scala Native, Scala.js and Scala.js WebAssembly, from the same
sources.

- **JVM:** benchmarks are generated and measured by upstream JMH 1.37, unchanged.
- **Native, JS and Wasm:** a macro derives each benchmark's harness at compile time, with the benchmark call
  inlined into the measured loop, and the SMH runtime executes it.

See [compatibility](docs/compatibility.md) for supported versions, features per platform and the differences
from JMH.

## Setup

Add the plugin to `project/plugins.sbt`:

```scala
addSbtPlugin("io.github.wojciechmazur" % "sbt-microbench" % "1.0.0")
// Optionally: sbt-microbench depends on these versions, list them only to use newer ones.
addSbtPlugin("pl.project13.scala" % "sbt-jmh" % "0.4.8")
addSbtPlugin("org.scala-native" % "sbt-scala-native" % "0.5.14")
addSbtPlugin("org.scala-js" % "sbt-scalajs" % "1.22.0")
```

Enable `JmhPlugin` on the benchmark project. The microbench plugins are auto plugins, each activated by the plugins a
project already enables:

| Plugin | Activated on projects that enable | Adds |
| --- | --- | --- |
| `MicrobenchPlugin` | `JmhPlugin` | the `microbench` library of the plugin's version, `@Platforms` support and the HTML and LaTeX formats on the JVM |
| `NativeMicrobenchPlugin` | `JmhPlugin` and `ScalaNativePlugin` | the Scala Native backend, replacing upstream JMH |
| `ScalaJSMicrobenchPlugin` | `JmhPlugin` and `ScalaJSPlugin` | the Scala.js and Wasm backend, replacing upstream JMH |

`nativePlatform` and `jsPlatform` enable `ScalaNativePlugin` and `ScalaJSPlugin` on their rows, so one
`enablePlugins(JmhPlugin)` covers every platform of the matrix:

```scala
val scalaVersions = Seq("3.3.9")

lazy val benchmarks = projectMatrix
  .in(file("benchmarks"))
  .enablePlugins(JmhPlugin)
  .jvmPlatform(scalaVersions)
  .nativePlatform(scalaVersions)
  .jsPlatform(scalaVersions)
```

## Write benchmarks

Benchmarks use the JMH annotations. Import them from `microbench`, or keep existing `org.openjdk.jmh`
imports:

```scala
import microbench.*

@State(Scope.Thread)
@BenchmarkMode(Array(Mode.AverageTime))
class Example:
  @Param(Array("8", "64")) var size: Int = 0

  @Benchmark def run(blackhole: Blackhole): Int =
    blackhole.consume(size)
    size
```

`@Platforms` restricts where a class or method runs. Class, inherited and method restrictions intersect, and every
body must still compile on every platform:

```scala
@Platforms(Array(Platform.JVM, Platform.Native), reason = "Needs concurrent group workers")
class ConcurrentBenchmarks:
  @Benchmark @Group("workers") def read(): Int = 1
  @Benchmark @Group("workers") def write(): Int = 2
```

Wide selections skip benchmarks that cannot run on the current platform. Naming such a benchmark exactly is an
error.

### Asynchronous benchmarks

`@AsyncBenchmark` measures a benchmark until its result completes rather than until the method returns, on every
platform, including Scala.js and Wasm, where nothing can block:

```scala
import scala.concurrent.{ExecutionContext, Future}
import microbench.*

@State(Scope.Benchmark)
class FutureBenchmarks:
  given ExecutionContext = ExecutionContext.global

  @Benchmark @AsyncBenchmark def chained(): Future[Int] = Future(1).flatMap(x => Future(x + 1))
```

`Future` results are built in, and so are `CompletionStage` on the JVM and `js.Promise` on Scala.js. Other result
types need a `given microbench.AsyncResult` declared in the benchmark class, inherited by it or declared in its
companion object. As JMH requires, a benchmark class with fields, givens included, is a `@State`:

```scala
@State(Scope.Benchmark)
class IOBenchmarks:
  given AsyncResult[IO[Any]] = (io, completion) =>
    io.unsafeRunAsync(_.fold(completion.fail, completion.succeed))(using IORuntime.global)

  @Benchmark @AsyncBenchmark def pure(): IO[Int] = IO.pure(1)
```

Upstream JMH cannot await results, so `Jmh/run` on the JVM refuses `@AsyncBenchmark` benchmarks; run them on the
JVM through [`microbench.run`](#register-suites-manually). A synchronous benchmark that returns an awaitable result
is warned about at compile time: only creating the result is measured. See
[compatibility](docs/compatibility.md#asynchronous-benchmarks) for how the time is measured.

## Run

`Jmh/run` takes the JMH command-line options on every platform:

```text
sbt "benchmarksNative/Jmh/run -l"
sbt "benchmarksNative/Jmh/run Example -wi 3 -i 5 -f 2"
sbt "benchmarksJS/Jmh/run Example -rf json -rff results.json"
sbt "benchmarks/Jmh/run Example -rf html -rff results.html"
```

Result formats are `text`, `csv`, `scsv`, `json`, `latex` and `html`. The programmatic API is available too:
`microbench.Runner` with `OptionsBuilder`, as in JMH.

## Register suites manually

Benchmarks also run without `JmhPlugin`: depend on `microbench` and list the benchmark classes in a main method.
`suite[T]` derives a class's harness at compile time, and `run` takes the same command-line options as `Jmh/run`.
Benchmark classes must be top-level classes in a named package.

```scala
lazy val benchmarks = projectMatrix
  .in(file("benchmarks"))
  .settings(libraryDependencies += "io.github.wojciechmazur" %% "microbench" % "1.0.0")
  // Forked trials start the running JVM again, which must not be sbt itself.
  .jvmPlatform(scalaVersions, Seq(run / fork := true))
  .nativePlatform(scalaVersions)
```

```scala
package example

import microbench.{run, suite}

@main def benchmarks(args: String*): Unit = run(args)(
  suite[Example],
  suite[ConcurrentBenchmarks]
)
```

```text
sbt "benchmarks/run -l"
sbt "benchmarksNative/run Example -wi 3 -i 5 -f 2"
```

sbt's Scala.js `run` takes no arguments, so on Scala.js use `Jmh/run` or [scala-cli](#run-with-scala-cli). The SMH runtime
measures on every platform: unlike `Jmh/run`, the JVM uses SMH's own harness rather than upstream JMH; see
[compatibility](docs/compatibility.md#running-without-sbt). Build Native in a release mode, such as
`nativeConfig ~= (_.withMode(scala.scalanative.build.Mode.releaseFull))`: a debug build runs, but warns that its
measurements are not representative.

## Run with scala-cli

The same main method runs with scala-cli:

```scala
//> using dep io.github.wojciechmazur::microbench::1.0.0
//> using nativeMode release-full
//> using nativeMultithreading
//> using jsMode release
//> using nativeVersion 0.5.14

import microbench.{run, suite}

@main def benchmarks(args: String*): Unit = run(args)(
  suite[Example],
  suite[ConcurrentBenchmarks]
)
```

`nativeVersion` must be at least the Scala Native version the library is built with.

```text
scala-cli run . -- -l
scala-cli run . --native -- Example -wi 3 -i 5 -f 2
scala-cli run . --js -- Example -rf json -rff results.json
```

The `nativeMode` and `jsMode` directives matter: a debug build runs, but warns that its measurements are not
representative. [examples/scala-cli](examples/scala-cli) is a complete project.

If linking Native with Scala Native 0.5.14 fails with a `StackOverflowError` and hangs, give the linker a larger
stack: `JAVA_TOOL_OPTIONS=-Xss8m scala-cli run . --native`, or in PowerShell
`$env:JAVA_TOOL_OPTIONS="-Xss8m"; scala-cli run . --native`.

## Versioning

Releases follow [Semantic Versioning](https://semver.org) from 1.0.0, published with `versionScheme := "semver-spec"`:

- **Patch** releases (1.0.x) fix bugs and are binary and source compatible.
- **Minor** releases (1.x.0) add features and are binary compatible with earlier 1.x releases.
- **Major** releases may break binary or source compatibility.

The public API is the `microbench` package (annotations, `suite`, `run` and the runner API), the JMH API provided
under `org.openjdk.jmh` on Scala Native and Scala.js, the sbt plugin's settings and tasks, and the command-line
options. `microbench.internal` and `microbench.runtime` are implementation details. Keep every `microbench` module and
`sbt-microbench` on the same version; the sbt plugin adds the libraries of its own version.

## Contributing

See [CONTRIBUTING.md](CONTRIBUTING.md).

## License

GPLv2 with the Classpath Exception: linking benchmarks with this library does not put them under the GPL. The JMH
API and measurement semantics are ported from OpenJDK JMH 1.37. See [LICENSE](LICENSE) and [NOTICE](NOTICE).
