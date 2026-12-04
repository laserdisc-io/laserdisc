/*
 * Copyright (c) 2018-2026 LaserDisc
 *
 * Permission is hereby granted, free of charge, to any person obtaining a copy of
 * this software and associated documentation files (the "Software"), to deal in
 * the Software without restriction, including without limitation the rights to
 * use, copy, modify, merge, publish, distribute, sublicense, and/or sell copies of
 * the Software, and to permit persons to whom the Software is furnished to do so,
 * subject to the following conditions:
 *
 * The above copyright notice and this permission notice shall be included in all
 * copies or substantial portions of the Software.
 *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY, FITNESS
 * FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR
 * COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER
 * IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN
 * CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
 */

package laserdisc.fs2.bench

import org.openjdk.jmh.annotations.*
import redis.clients.jedis.UnifiedJedis

/** GETs per second, with several callers sharing one client. Each caller waits for its GET to come back before sending the next */
@BenchmarkMode(Array(Mode.Throughput))
class CallersBench extends ClientBench {

  @Param(Array("1", "16", "256"))
  var callers: Int = 0

  private var run: () => Unit = null

  override protected def write(jedis: UnifiedJedis): Unit =
    Server.callerKeys(callers).foreach(jedis.set(_, Server.Value))

  override protected def prepare(driver: Driver): Unit = {
    val keys = Server.callerKeys(callers).map(name => driver.key(name))
    run = () => driver.callers(keys, CallersBench.Gets / callers)
  }

  @Benchmark
  @OperationsPerInvocation(CallersBench.Gets)
  def gets(): Unit = run()
}

object CallersBench {

  // how many GETs each run of the benchmark sends, split between the callers
  final val Gets = 2048
}
