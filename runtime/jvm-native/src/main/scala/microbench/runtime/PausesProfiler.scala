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

import java.util.concurrent.TimeUnit
import java.util.concurrent.locks.LockSupport

import scala.collection.concurrent.TrieMap
import scala.collection.mutable.ArrayBuffer

import org.openjdk.jmh.results.AggregationPolicy

/** `-prof pauses`, as JMH's `PausesProfiler`: a thread sleeps for a short period over and over, and each oversleep
  * past a threshold is a pause of every thread, recorded as the oversleep plus half the period.
  */
final class PausesProfiler(threadsUnsupported: => Option[String]) extends Profiler:
  def name: String = "pauses"
  def description: String = "Pauses profiler, detecting stops of every thread by oversleeping"
  override def unsupported: Option[String] = threadsUnsupported

  override def options: Vector[(String, String)] = Vector(
    "period" -> "requested sleep, microseconds, 50 by default",
    "threshold" -> "oversleep that counts as a pause, microseconds; calibrated at the start by default"
  )

  def session(options: Map[String, String], threads: Int): ProfilerSession =
    val period = TimeUnit.MICROSECONDS.toNanos(Profilers.positiveOption(options, "period", 50))
    val threshold =
      if options.contains("threshold") then
        TimeUnit.MICROSECONDS.toNanos(Profilers.positiveOption(options, "threshold", 0))
      else PausesProfiler.calibrated(period)
    new PausesProfiler.Session(period, threshold)

object PausesProfiler:

  private val calibrations = TrieMap.empty[Long, Long]

  /** As JMH: the largest oversleep of up to 10000 periods or three seconds, once per period and process. */
  def calibrated(period: Long): Long = calibrations.getOrElseUpdate(period, calibrate(period))

  private def calibrate(period: Long): Long =
    val deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(3)
    var largest = 0L
    var samples = 0
    var last = System.nanoTime()
    while samples < 10000 && last < deadline do
      LockSupport.parkNanos(period)
      val now = System.nanoTime()
      largest = math.max(largest, now - last - period)
      last = now
      samples += 1
    largest

  final class Session(period: Long, threshold: Long) extends ProfilerSession:
    @volatile private var running = false
    private var detector: Thread = null
    // Written by the detector only; read after it is joined.
    private val pauses = ArrayBuffer.empty[Long]

    override def iterationStart(measurement: Boolean): Unit =
      pauses.clear()
      running = true
      detector = new Thread(() => detect(), "microbench-pauses")
      detector.setDaemon(true)
      detector.setPriority(Thread.MAX_PRIORITY)
      detector.start()

    private def detect(): Unit =
      var last = System.nanoTime()
      while running do
        LockSupport.parkNanos(period)
        val now = System.nanoTime()
        val late = now - last - period
        if late > threshold then pauses += late + period / 2
        last = now

    private def stopDetector(): Unit =
      running = false
      if detector != null then detector.join()
      detector = null

    def iterationStop(allOperations: Long): Vector[ProfilerResult] =
      stopDetector()
      val millis = pauses.toVector.map(_ / 1e6)
      Vector(
        ProfilerResult("pauses", millis.sum, "ms", AggregationPolicy.SUM),
        ProfilerResult("pauses.count", millis.size.toDouble, "#", AggregationPolicy.SUM)
      ) ++ Option.when(millis.nonEmpty)(ProfilerResult("pauses.max", millis.max, "ms", AggregationPolicy.MAX))

    override def trialStop(): Map[Int, Vector[ProfilerResult]] =
      stopDetector()
      Map.empty

  end Session

end PausesProfiler
