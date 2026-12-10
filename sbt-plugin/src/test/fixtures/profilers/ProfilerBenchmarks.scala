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
package microbench.examples.profilers

import java.util.concurrent.TimeUnit

import microbench.*

/** Known-answer benchmarks for `-prof gc`: no allocation, and one array of a given length per operation. */
@State(Scope.Thread)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.NANOSECONDS)
class AllocationFree:
  var values: Array[Int] = Array.tabulate(256)(identity)

  @Benchmark def noop(): Unit = ()

  @Benchmark def sum(): Int =
    var total = 0
    var i = 0
    while i < values.length do
      total += values(i); i += 1
    total

@State(Scope.Thread)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.NANOSECONDS)
class AllocationBytes:
  @Param(Array("64", "1000")) var size: Int = 0

  @Benchmark def bytes(): Array[Byte] = new Array[Byte](size)

  // On Node.js, unlike byte array contents, reference array elements are on the V8 heap.
  @Benchmark def references(): Array[AnyRef] = new Array[AnyRef](size)

/** One MiB per operation on the heap of every platform, so that every iteration collects. */
@State(Scope.Thread)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MICROSECONDS)
class AllocationChurn:
  @Benchmark def churn(): Array[AnyRef] = new Array[AnyRef](1 << 17)

/** Known answer for `-prof mempool`: 2^20 live objects in the benchmark state, against none. */
@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.AverageTime))
class FootprintLarge:
  var retained: Array[AnyRef] = Array.fill(1 << 20)(new Object)

  @Benchmark def touch(): Int = retained.length

@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.AverageTime))
class FootprintSmall:
  var retained: Array[AnyRef] = Array.empty

  @Benchmark def touch(): Int = retained.length
