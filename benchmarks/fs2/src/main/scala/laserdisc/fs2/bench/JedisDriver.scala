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

import redis.clients.jedis.*

import java.util.concurrent.{Callable, ExecutorService, Executors}

/** A pool of connections and a thread for each caller, as Jedis waits for each reply */
final class JedisDriver private (jedis: UnifiedJedis, threads: ExecutorService) extends Driver {

  override type K = String

  private var subscription: Option[(JedisPubSub, Thread)] = None

  override def key(name: String): String = name

  override def get(key: String): Any = jedis.get(key)

  override def set(key: String, value: String): Any = jedis.set(key, value)

  override def callers(keys: IndexedSeq[String], each: Int): Unit =
    keys
      .map { key =>
        threads.submit(new Callable[Unit] {
          override def call(): Unit = (1 to each).foreach(_ => jedis.get(key))
        })
      }
      .foreach(_.get())

  override def batch(keys: IndexedSeq[String], value: String): Unit = {
    val pipeline = jedis.pipelined()
    try {
      keys.foreach(pipeline.set(_, value))
      pipeline.sync()
    } finally pipeline.close()
  }

  override def mget(keys: IndexedSeq[String]): Any = jedis.mget(keys*)

  override def lrange(key: String, count: Int): Any = jedis.lrange(key, 0L, count - 1L)

  override def hgetall(key: String): Any = jedis.hgetAll(key)

  override def subscribe(channel: String, received: () => Unit): Unit = {
    val subscribed = new java.util.concurrent.CountDownLatch(1)
    val listener   = new JedisPubSub {
      override def onSubscribe(channel: String, subscribedChannels: Int): Unit = subscribed.countDown()
      override def onMessage(channel: String, message: String): Unit           = received()
    }
    val thread = new Thread(() => jedis.subscribe(listener, channel))
    thread.start()
    subscribed.await()
    subscription = Some((listener, thread))
  }

  override def publish(channel: String, message: String, times: Int): Unit = {
    val pipeline = jedis.pipelined()
    try {
      (1 to times).foreach(_ => pipeline.publish(channel, message))
      pipeline.sync()
    } finally pipeline.close()
  }

  override def close(): Unit = {
    subscription.foreach { case (listener, thread) =>
      listener.unsubscribe()
      thread.join()
    }
    threads.shutdown()
    jedis.close()
  }
}

object JedisDriver {

  // enough connections and threads for the most callers a benchmark has
  private val MaxCallers = 256

  def apply(resp3: Boolean, node: Server.Node, cluster: Boolean): Driver = {
    val config  = DefaultJedisClientConfig.builder().protocol(if (resp3) RedisProtocol.RESP3 else RedisProtocol.RESP2).build()
    val pool    = new ConnectionPoolConfig()
    val address = new HostAndPort(node.host, node.port)
    pool.setMaxTotal(MaxCallers)
    pool.setMaxIdle(MaxCallers)
    val jedis =
      if (cluster)
        RedisClusterClient.builder().nodes(java.util.Collections.singleton(address)).clientConfig(config).poolConfig(pool).build()
      else RedisClient.builder().hostAndPort(address).clientConfig(config).poolConfig(pool).build()
    new JedisDriver(jedis, Executors.newFixedThreadPool(MaxCallers))
  }
}
