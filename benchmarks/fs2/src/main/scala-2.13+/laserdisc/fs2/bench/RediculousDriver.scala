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

import cats.effect.IO
import cats.effect.unsafe.IORuntime
import cats.syntax.all.*
import com.comcast.ip4s.{Host, Port}
import io.chrisdavenport.rediculous.{Redis, RedisCommands, RedisConnection, RedisPubSub}

/** One queued connection shared by every caller, with rediculous's defaults. rediculous speaks RESP2 only */
final class RediculousDriver private (connection: RedisConnection[IO], release: IO[Unit]) extends Driver {

  override type K = String

  private type R[A] = Redis[IO, A]

  private implicit val runtime: IORuntime = IORuntime.global

  private var unsubscribe: IO[Unit] = IO.unit

  private def run[A](redis: R[A]): A = redis.run(connection).unsafeRunSync()

  override def key(name: String): String = name

  override def get(key: String): Any = run(RedisCommands.get[R](key))

  override def set(key: String, value: String): Any = run(RedisCommands.set[R](key, value))

  override def callers(keys: IndexedSeq[String], each: Int): Unit =
    keys.toList.parTraverse_(key => RedisCommands.get[R](key).run(connection).replicateA_(each)).unsafeRunSync()

  override def batch(keys: IndexedSeq[String], value: String): Unit =
    keys.toList.parTraverse_(RedisCommands.set[R](_, value).run(connection)).unsafeRunSync()

  override def mget(keys: IndexedSeq[String]): Any = run(RedisCommands.mget[R](keys.head, keys.tail*))

  override def lrange(key: String, count: Int): Any = run(RedisCommands.lrange[R](key, 0L, count - 1L))

  override def hgetall(key: String): Any = run(RedisCommands.hgetall[R](key))

  override def subscribe(channel: String, received: () => Unit): Unit = {
    val subscribed = for {
      pubsub <- RedisPubSub.fromConnection(connection)
      _      <- pubsub.subscribe(channel, _ => IO(received())).toResource
      _      <- pubsub.runMessages.background
    } yield ()
    unsubscribe = subscribed.allocated.unsafeRunSync()._2
  }

  // the subscriber's connection is subscribed, so PUBLISH goes on the shared one
  override def publish(channel: String, message: String, times: Int): Unit =
    List.fill(times)(channel).parTraverse_(RedisCommands.publish[R](_, message).run(connection)).unsafeRunSync()

  override def close(): Unit = (unsubscribe >> release).unsafeRunSync()
}

object RediculousDriver {

  def apply(resp3: Boolean, node: Server.Node, cluster: Boolean): Driver = {
    implicit val runtime: IORuntime = IORuntime.global
    if (resp3) sys.error("rediculous speaks RESP2 only")
    val host   = Host.fromString(node.host).getOrElse(sys.error(s"${node.host} isn't a host"))
    val port   = Port.fromInt(node.port).getOrElse(sys.error(s"${node.port} isn't a port"))
    val opened =
      if (cluster) RedisConnection.cluster[IO].withHost(host).withPort(port).build
      else RedisConnection.queued[IO].withHost(host).withPort(port).build
    val (connection, release) = opened.allocated.unsafeRunSync()
    new RediculousDriver(connection, release)
  }
}
