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

/** SETs and GETs per second of a value of `size` bytes */
@BenchmarkMode(Array(Mode.Throughput))
class ValueBench extends ClientBench {

  @Param(Array("10", "1024", "102400", "2097152"))
  var size: Int = 0

  private var get: () => Any = null

  private var set: () => Any = null

  override protected def write(jedis: UnifiedJedis): Unit = {
    jedis.set(Server.valueKey(size), Server.value(size))
    ()
  }

  override protected def prepare(driver: Driver): Unit = {
    val (read, written, value) = (driver.key(Server.valueKey(size)), driver.key(s"bench:set:$size"), Server.value(size))
    get = () => driver.get(read)
    set = () => driver.set(written, value)
  }

  @Benchmark
  def gets(): Any = get()

  @Benchmark
  def sets(): Any = set()
}
