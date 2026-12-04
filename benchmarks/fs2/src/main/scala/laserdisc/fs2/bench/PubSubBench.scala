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

import java.util.concurrent.atomic.AtomicLong
import java.util.concurrent.{CountDownLatch, TimeUnit}

/** Messages per second, from publishing 1000 at a time to receiving them all. GLIDE can only subscribe over RESP3 */
@BenchmarkMode(Array(Mode.Throughput))
class PubSubBench extends ClientBench {

  @volatile private var expected: CountDownLatch = null

  private val received = new AtomicLong

  private var run: () => Unit = null

  override protected def write(jedis: UnifiedJedis): Unit = ()

  override protected def prepare(driver: Driver): Unit = {
    driver.subscribe(
      Server.Channel,
      () => {
        received.incrementAndGet()
        val latch = expected
        if (latch ne null) latch.countDown()
      }
    )
    val channel = driver.key(Server.Channel)
    // some clients start listening a little after subscribing: publish until a message arrives
    val giveUp = System.nanoTime() + TimeUnit.SECONDS.toNanos(10)
    while (received.get() == 0L) {
      if (System.nanoTime() > giveUp) sys.error(s"$client's subscriber received nothing in 10 seconds")
      driver.publish(channel, Server.Value, 1)
      Thread.sleep(10L)
    }
    Thread.sleep(100L)
    run = () => {
      val latch = new CountDownLatch(PubSubBench.Messages)
      expected = latch
      driver.publish(channel, Server.Value, PubSubBench.Messages)
      if (!latch.await(30L, TimeUnit.SECONDS)) sys.error(s"$client's subscriber missed ${latch.getCount} messages")
    }
  }

  @Benchmark
  @OperationsPerInvocation(PubSubBench.Messages)
  def messages(): Unit = run()
}

object PubSubBench {

  final val Messages = 1000
}
