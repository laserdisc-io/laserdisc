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

/** Commands per second that read many values: MGET of 100 keys, LRANGE of 1000 items and HGETALL of 1000 fields */
@BenchmarkMode(Array(Mode.Throughput))
class ReadsBench extends ClientBench {

  private var mget: () => Any = null

  private var lrange: () => Any = null

  private var hgetall: () => Any = null

  override protected def write(jedis: UnifiedJedis): Unit = {
    Server.mgetKeys(ReadsBench.Keys).foreach(jedis.set(_, Server.Value))
    Server.list(jedis, ReadsBench.Elements)
    Server.hash(jedis, ReadsBench.Fields)
  }

  override protected def prepare(driver: Driver): Unit = {
    val (keys, list, hash) =
      (Server.mgetKeys(ReadsBench.Keys).map(name => driver.key(name)), driver.key(Server.ListKey), driver.key(Server.HashKey))
    mget = () => driver.mget(keys)
    lrange = () => driver.lrange(list, ReadsBench.Elements)
    hgetall = () => driver.hgetall(hash)
  }

  @Benchmark
  def mget100(): Any = mget()

  @Benchmark
  def lrange1000(): Any = lrange()

  @Benchmark
  def hgetall1000(): Any = hgetall()
}

object ReadsBench {

  final val Keys     = 100
  final val Elements = 1000
  final val Fields   = 1000
}
