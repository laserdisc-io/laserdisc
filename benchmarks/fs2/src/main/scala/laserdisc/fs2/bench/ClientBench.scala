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

/** The clients and protocols every benchmark runs with. Before it runs, a benchmark writes its data and opens the client */
@State(Scope.Benchmark)
@Fork(1)
@Warmup(iterations = 3, time = 2)
@Measurement(iterations = 5, time = 2)
abstract class ClientBench {

  @Param(Array("laserdisc", "lettuce", "jedis", "glide", "redis4cats", "rediculous"))
  var client: String = null

  @Param(Array("2", "3"))
  var protocol: String = null

  private var driver: Driver = null

  protected def cluster: Boolean = false

  /** Writes the data the benchmark reads */
  protected def write(jedis: UnifiedJedis): Unit

  /** Prepares the commands the benchmark sends */
  protected def prepare(driver: Driver): Unit

  @Setup
  def open(): Unit = {
    val node = if (cluster) Server.cluster else Server.single
    Server.write(node, cluster)(write)
    driver = Driver.open(client, protocol, node, cluster)
    prepare(driver)
  }

  @TearDown
  def close(): Unit = driver.close()
}
