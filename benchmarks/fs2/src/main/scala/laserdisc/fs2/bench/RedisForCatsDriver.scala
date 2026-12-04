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

import cats.effect.unsafe.IORuntime
import cats.effect.{IO, Resource}
import cats.syntax.all.*
import dev.profunktor.redis4cats.connection.{RedisClient, RedisClusterClient}
import dev.profunktor.redis4cats.data.{RedisChannel, RedisCodec}
import dev.profunktor.redis4cats.effect.Log
import dev.profunktor.redis4cats.pubsub.PubSub
import dev.profunktor.redis4cats.{Redis, RedisCommands}
import io.lettuce.core.cluster.{ClusterClientOptions, RedisClusterClient as LettuceClusterClient}
import io.lettuce.core.protocol.ProtocolVersion
import io.lettuce.core.{ClientOptions, RedisURI}

/** One connection shared by every caller. redis4cats is built on Lettuce */
final class RedisForCatsDriver private (
    commands: RedisCommands[IO, String, String],
    client: Option[RedisClient],
    release: IO[Unit]
) extends Driver {

  override type K = String

  private implicit val runtime: IORuntime = IORuntime.global

  private implicit val log: Log[IO] = Log.NoOp.instance

  private var unsubscribe: IO[Unit] = IO.unit

  private var publisher: Option[(String, String) => IO[Long]] = None

  private def run[A](io: IO[A]): A = io.unsafeRunSync()

  override def key(name: String): String = name

  override def get(key: String): Any = run(commands.get(key))

  override def set(key: String, value: String): Any = run(commands.set(key, value))

  override def callers(keys: IndexedSeq[String], each: Int): Unit =
    run(keys.toList.parTraverse_(key => commands.get(key).replicateA_(each)))

  override def batch(keys: IndexedSeq[String], value: String): Unit =
    run(keys.toList.parTraverse_(commands.set(_, value)))

  override def mget(keys: IndexedSeq[String]): Any = run(commands.mGet(keys.toSet))

  override def lrange(key: String, count: Int): Any = run(commands.lRange(key, 0L, count - 1L))

  override def hgetall(key: String): Any = run(commands.hGetAll(key))

  override def subscribe(channel: String, received: () => Unit): Unit = {
    val subscribed = for {
      subscriber <- PubSub.mkSubscriberConnection[IO, String, String](standalone, RedisCodec.Utf8)
      publisher  <- PubSub.mkPublisherConnection[IO, String, String](standalone, RedisCodec.Utf8)
      _          <- subscriber.subscribe(RedisChannel(channel)).foreach(_ => IO(received())).compile.drain.background
    } yield publisher
    val (opened, close) = run(subscribed.allocated)
    publisher = Some((channel, message) => opened.publish(RedisChannel(channel), message))
    unsubscribe = close
  }

  override def publish(channel: String, message: String, times: Int): Unit = {
    val publish = publisher.getOrElse(sys.error("redis4cats publishes on the publisher's connection, opened with the subscriber's"))
    run(List.fill(times)(channel).parTraverse_(publish(_, message)))
  }

  override def close(): Unit = run(unsubscribe >> release)

  private def standalone: RedisClient = client.getOrElse(sys.error("the benchmarks subscribe on a server of its own only"))
}

object RedisForCatsDriver {

  def apply(resp3: Boolean, node: Server.Node, cluster: Boolean): Driver = {
    implicit val runtime: IORuntime = IORuntime.global
    implicit val log: Log[IO]       = Log.NoOp.instance
    val protocol                    = if (resp3) ProtocolVersion.RESP3 else ProtocolVersion.RESP2
    val uri                         = s"redis://${node.host}:${node.port}"
    val opened: Resource[IO, (RedisCommands[IO, String, String], Option[RedisClient])] =
      if (cluster) {
        val underlying = Resource.make(IO {
          val client = LettuceClusterClient.create(RedisURI.create(uri))
          client.setOptions(ClusterClientOptions.builder().protocolVersion(protocol).build())
          // needed when redis4cats doesn't open the cluster client itself
          client.refreshPartitions()
          client
        })(client => IO(client.shutdown()))
        for {
          client   <- underlying
          commands <- Redis[IO].fromClusterClient(RedisClusterClient.fromUnderlying(client), RedisCodec.Utf8)()
        } yield (commands, None)
      } else
        for {
          client   <- RedisClient[IO].withOptions(uri, ClientOptions.builder().protocolVersion(protocol).build())
          commands <- Redis[IO].fromClient(client, RedisCodec.Utf8)
        } yield (commands, Some(client))
    val ((commands, client), release) = opened.allocated.unsafeRunSync()
    new RedisForCatsDriver(commands, client, release)
  }
}
