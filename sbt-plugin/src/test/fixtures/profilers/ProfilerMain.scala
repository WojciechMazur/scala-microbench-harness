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

import microbench.{run, suite}

/** The JVM through SMH's own harness rather than upstream JMH. */
@main def profilerBenchmarks(args: String*): Unit =
  run(args)(
    suite[AllocationFree],
    suite[AllocationBytes],
    suite[AllocationChurn],
    suite[Footprint],
    suite[Pauses],
    suite[DeoptsUnstable],
    suite[DeoptsStable],
    suite[Stacks],
    suite[Spin]
  )
