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

/** A session whose work runs on a daemon thread from the start of each iteration to its end. */
abstract class BackgroundThreadSession(threadName: String, priority: Int = Thread.NORM_PRIORITY)
    extends ProfilerSession:
  @volatile private var running = false
  private var thread: Thread = null

  /** Clears the last iteration's state, before the thread starts. */
  protected def reset(): Unit

  /** One step of the thread's work, repeated until the iteration stops. */
  protected def step(): Unit

  /** The iteration's results, after the thread has stopped. */
  protected def results(allOperations: Long): Vector[ProfilerResult]

  override def iterationStart(measurement: Boolean): Unit =
    reset()
    running = true
    thread = new Thread(() => while running do step(), threadName)
    thread.setDaemon(true)
    thread.setPriority(priority)
    thread.start()

  private def stop(): Unit =
    running = false
    if thread != null then thread.join()
    thread = null

  def iterationStop(allOperations: Long): Vector[ProfilerResult] =
    stop()
    results(allOperations)

  override def trialStop(): Map[Int, Vector[ProfilerResult]] =
    stop()
    Map.empty

end BackgroundThreadSession
