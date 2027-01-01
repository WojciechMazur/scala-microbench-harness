# Compatibility

SMH runs JMH 1.37 benchmarks written in Scala 3 on the JVM, Scala Native, Scala.js and Scala.js
WebAssembly. On the JVM, benchmarks are generated and run by upstream JMH; SMH only adds platform
selection (`@Platforms`) and the HTML and LaTeX result formats. On the other platforms, a macro derives the
benchmark harness at compile time and the SMH runtime executes it.

## Platforms

| | JVM | Native | JS | Wasm |
| --- | --- | --- | --- | --- |
| Harness | upstream JMH | derived by macro | derived by macro | derived by macro |
| Benchmark threads | any | any | 1 | 1 |
| Forks | JVM processes | fresh processes | fresh Node.js processes | fresh Node.js processes |
| Process containment | JMH | process groups (POSIX), job objects (Windows) | process groups (POSIX), best effort on Windows | as JS |
| Collection requests (`-gc`) | yes | yes | needs `--expose-gc` | needs `--expose-gc` |
| Profilers (`-prof`) | yes | [`gc`, `mempool`, `pauses`, `stack`, `perfnorm`, `perfasm`](#profilers) | [`gc`, `mempool`, `comp`, `stack`](#profilers) | [`gc`, `mempool`](#profilers) |

## Profilers

On the JVM with sbt, upstream JMH provides all of its profilers. Elsewhere, and on the JVM with `microbench.run`,
SMH implements the following with JMH's names, options and result labels; `-lprof` lists them with the reason a
profiler cannot run on the current platform.

| Profiler | Results | JVM (`microbench.run`) | Native | JS / Wasm |
| --- | --- | --- | --- | --- |
| `gc` | `gc.alloc.rate` (MB/sec), `gc.alloc.rate.norm` (B/op), `gc.count`, `gc.time` | per-thread allocation counters and collector MXBeans | the same MXBeans; allocation needs GC metrics, on by default (`GarbageCollectorConfig.withMetricsEnabled`); no `gc.count` with the `none` GC | V8 heap statistics and `v8.GCProfiler`; on JS, typed array contents outside the V8 heap, such as `Array[Byte]` data, are not counted |
| `mempool` | peak use of every memory pool per iteration, its code pools and the total, KiB | memory pool MXBeans | the same MXBeans: the small and large object spaces, or one heap; needs GC metrics | V8 heap spaces: the largest use before each collection and at the end of the iteration |
| `pauses` | `pauses` (ms), `pauses.count`, `pauses.max` (ms) | yes | needs multithreading | no: no thread beside the benchmark |
| `comp` | `compiler.time.profiled` (ms), and on the JVM `compiler.time.total` (ms) | compilation MXBean | no: compiled ahead of time | JS: V8's `--trace-opt` and `--trace-deopt` in measurement iterations, with `compiler.compilations` and `compiler.deopts`, for a fork's whole measurement; needs forks; no on Wasm |
| `stack` | the most frequent top frames by thread state, as text | JMH's thread dumps of the benchmark threads; options `lines` and `period` (ms) | the operating system's sampler over the whole process, `sample` on macOS and `perf` on Linux; frames where threads wait are WAITING; no on Windows | JS: V8's sampling CPU profiler, `lines` and `period` (µs); no on Wasm |
| `perfnorm` | `perf stat` counters of the whole process during the measurement per operation, `#/op`, with `CPI` and `IPC` | Linux `perf`; option `events`, JMH's defaults otherwise; JMH's `delay`, `length`, `interval`, `filter` and `useDefaultStat` are not supported | as the JVM | no |
| `perfasm` | the hottest functions of the executable with their disassembly annotated by sampled program counters, as text | no: JIT-compiled code needs HotSpot's hsdis, use upstream JMH | `perf record` on Linux, DTrace on macOS (needs root), `objdump` to disassemble; options `top` (functions, 5), `frequency` (Hz, 997) | no |

Profiler results are secondary results and appear in every result format; `stack` and `perfasm` are printed after the results and in the text report. As in JMH, `gc.alloc.rate.norm` counts
everything the benchmark and the harness allocate from iteration setup to iteration teardown, divided by all
operations of the iteration. `pauses` detects stops of every thread by oversleeping, so collections back to back
count as one pause; JMH's `pauses` percentiles and `pauses.avg` are not reported.

## API

| Feature | JVM | Native | JS / Wasm |
| --- | --- | --- | --- |
| Modes: throughput, average, sample, single shot | yes | yes | yes |
| Batching and operations per invocation | yes | yes | yes |
| `@State` scopes `Thread`, `Benchmark`, `Group` | yes | yes | yes, one worker |
| `@Setup` / `@TearDown` at every level, dependent states | yes | yes | yes |
| `@Group` and `@GroupThreads` | yes | yes | one active worker |
| `@Param`, including enums and overrides | yes | yes, non-`private` fields | yes, non-`private` fields |
| `@AuxCounters` | yes | yes | yes |
| `Blackhole`, `BenchmarkParams`, `IterationParams`, `ThreadParams`, `Control` | yes | yes | yes |
| `@Fork(jvmArgs = ...)` and other JVM options | yes (also with `microbench.run`) | ignored, with a warning | ignored, with a warning |
| `Runner`, `OptionsBuilder`, command-line options | yes | yes | yes |
| Custom `OutputFormat` | yes | yes | yes |
| Result formats: text, CSV, SCSV, JSON, LaTeX, HTML | yes | yes | yes |
| Bulk and individual warmup, extra warmup benchmarks | yes | yes | yes |
| `@Platforms` restrictions | yes | yes | yes |

## Asynchronous benchmarks

An `@AsyncBenchmark` operation lasts from the call of the benchmark method until its result completes. One
invocation is in flight at a time.

| | JVM (`microbench.run`) | Native | JS / Wasm |
| --- | --- | --- | --- |
| Waiting | the benchmark thread parks until completion | as the JVM; needs multithreading | the next invocation starts from the completion callback, without yielding to the event loop |
| Benchmark threads, groups | any | any | 1 |
| Forks | any | any | at least 1: an in-process run (`-f 0`) cannot wait |
| Upstream JMH (`Jmh/run`) | refused | | |

- **What is timed.** The clock is read just before the call and again in the completion callback, and only these
  spans are added up. The benchmark thread's wake-up after completion, the harness's scheduling of the next
  invocation and invocation-level fixtures are not measured. Whatever the effect runtime does to run the result and
  deliver it, such as a thread hop or starting a fiber, is measured; nothing is subtracted, as in JMH. Compare with a
  baseline benchmark, such as one returning `Future.unit`.
- **Modes.** All modes and batch sizes work as for synchronous benchmarks. A `SampleTime` sample is one batch of
  invocations. An iteration ends after the invocation in flight when its time is up.
- **Failures.** A failed result fails the benchmark as if it had thrown its error. A result that never completes
  fails the iteration by its timeout (`-to`); on Scala.js, a fork whose event loop runs out of work first fails at
  once.
- **Between iterations** on Scala.js, the event loop runs pending tasks, outside the measured time.
- **Fixtures** (`@Setup`, `@TearDown`) stay synchronous.

## Running without sbt

`microbench.run(args)(suite[A], suite[B])` runs benchmarks from any build tool, such as scala-cli. Benchmark
classes are listed explicitly: Scala Native and Scala.js cannot enumerate classes at run time, and only the build
tool knows which classes a compilation contains.

| | JVM | Native | JS / Wasm |
| --- | --- | --- | --- |
| Harness | derived by macro, as on Native | as with sbt | as with sbt |
| Forks | the same main class and class path, in a fresh JVM | as with sbt | the embedded Node.js host |
| Build information in results | Java version and vendor | Scala Native version, release or debug mode, GC, multithreading | Scala.js version, backend, optimization |

On the JVM, forks use JMH's compiler blackholes when the JVM supports them, apply `@CompilerControl` and
`@Fork(jvmArgs, jvmArgsAppend, jvmArgsPrepend)` as HotSpot options, and accept `-jvm`, `-jvmArgs`,
`-jvmArgsAppend` and `-jvmArgsPrepend`. Upstream JMH remains the reference on the JVM: it has more profilers and more
JVM-specific measures against false sharing and loop optimizations. With sbt, the JVM keeps using upstream JMH.

Scala.js benchmarks started with plain `node`, as scala-cli does, start the Node.js host themselves from a temporary
directory, with the same Node.js options.

## Differences from JMH

| Topic | Behaviour off the JVM |
| --- | --- |
| `private` `@Param` fields | Rejected at compile time. Use a public or `private[pkg]` `var`. |
| `@CompilerControl(DONT_INLINE)` on a benchmark method | The call is kept out of the measured loop. |
| `@CompilerControl(INLINE)` | Advisory; add Scala's `@inline` as well. Warned at compile time. |
| `@CompilerControl` on other methods | No effect; use `@noinline` or `@inline`. Warned at compile time. |
| Other `@CompilerControl` modes | Rejected at compile time. |
| Benchmark classes | Discovered in the benchmark project's own sources, not in dependencies. |
| Inner classes needing an outer instance, benchmarks declared in objects | Not supported. |
| Failures in custom `OutputFormat` callbacks | Fatal; JMH may ignore them. |
| Failures after a trial has completed | Fatal, as in JMH. |
| A benchmark returning a `Future` or another awaitable result | Measures creating the result, as JMH does, and is warned about at compile time; `@AsyncBenchmark` awaits it. |
| Supporting APIs | A subset of `org.openjdk.jmh`; the statistics types do not reproduce Commons Math exceptions. |
