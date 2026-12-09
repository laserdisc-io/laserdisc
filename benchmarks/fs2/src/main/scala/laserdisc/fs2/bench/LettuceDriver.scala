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

import io.lettuce.core.api.StatefulConnection
import io.lettuce.core.cluster.api.async.RedisClusterAsyncCommands
import io.lettuce.core.cluster.{ClusterClientOptions, RedisClusterClient}
import io.lettuce.core.protocol.ProtocolVersion
import io.lettuce.core.pubsub.{RedisPubSubAdapter, StatefulRedisPubSubConnection}
import io.lettuce.core.{AbstractRedisClient, ClientOptions, RedisClient, RedisURI}

import java.util.concurrent.{CompletableFuture, CompletionStage}

/** One connection shared by every caller, using the asynchronous API */
final class LettuceDriver private (
    client: AbstractRedisClient,
    connection: StatefulConnection[String, String],
    commands: RedisClusterAsyncCommands[String, String]
) extends Driver {

  override type K = String

  private var subscription: Option[StatefulRedisPubSubConnection[String, String]] = None

  override def key(name: String): String = name

  override def get(key: String): Any = commands.get(key).get()

  override def set(key: String, value: String): Any = commands.set(key, value).get()

  override def callers(keys: IndexedSeq[String], each: Int): Unit = {
    def caller(key: String, left: Int): CompletionStage[Unit] =
      if (left == 0) CompletableFuture.completedFuture(())
      else commands.get(key).thenCompose(_ => caller(key, left - 1))
    CompletableFuture.allOf(keys.map(caller(_, each).toCompletableFuture)*).join()
    ()
  }

  override def batch(keys: IndexedSeq[String], value: String): Unit =
    keys.map(commands.set(_, value)).foreach(_.get())

  override def mget(keys: IndexedSeq[String]): Any = commands.mget(keys*).get()

  override def lrange(key: String, count: Int): Any = commands.lrange(key, 0L, count - 1L).get()

  override def hgetall(key: String): Any = commands.hgetall(key).get()

  override def subscribe(channel: String, received: () => Unit): Unit = client match {
    case client: RedisClient =>
      val connection = client.connectPubSub()
      connection.addListener(new RedisPubSubAdapter[String, String] {
        override def message(channel: String, message: String): Unit = received()
      })
      connection.sync().subscribe(channel)
      subscription = Some(connection)
    case _ =>
      sys.error("the benchmarks subscribe on a server of its own only")
  }

  override def publish(channel: String, message: String, times: Int): Unit =
    Vector.fill(times)(commands.publish(channel, message)).foreach(_.get())

  override def close(): Unit = {
    subscription.foreach(_.close())
    connection.close()
    client.shutdown()
  }
}

object LettuceDriver {

  def apply(resp3: Boolean, node: Server.Node, cluster: Boolean): Driver = {
    val uri      = RedisURI.create(node.host, node.port)
    val protocol = if (resp3) ProtocolVersion.RESP3 else ProtocolVersion.RESP2
    if (cluster) {
      val client = RedisClusterClient.create(uri)
      client.setOptions(ClusterClientOptions.builder().protocolVersion(protocol).build())
      val connection = client.connect()
      new LettuceDriver(client, connection, connection.async())
    } else {
      val client = RedisClient.create(uri)
      client.setOptions(ClientOptions.builder().protocolVersion(protocol).build())
      val connection = client.connect()
      new LettuceDriver(client, connection, connection.async())
    }
  }
}
