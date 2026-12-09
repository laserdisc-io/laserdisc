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
import laserdisc.fs2.*
import laserdisc.{redis_8_10 as cmd, *}

final class LaserdiscDriver private (client: RedisClient[IO], release: IO[Unit], node: Server.Node) extends Driver {

  override type K = Key

  private implicit val runtime: IORuntime = IORuntime.global

  private var unsubscribe: IO[Unit] = IO.unit

  private def run[A](io: IO[A]): A = io.unsafeRunSync()

  override def key(name: String): Key = Key.unsafeFrom(name)

  override def get(key: Key): Any = run(client.send(cmd.get[String](key)).rethrow)

  override def set(key: Key, value: String): Any = run(client.send(cmd.set(key, value)).rethrow)

  override def callers(keys: IndexedSeq[Key], each: Int): Unit =
    run(keys.toList.parTraverse_(key => client.send(cmd.get[String](key)).rethrow.replicateA_(each)))

  // one send of all the SETs, as the other clients pipeline them
  override def batch(keys: IndexedSeq[Key], value: String): Unit =
    run(client.send(Protocols.traverse(keys)(key => Protocols(cmd.set(key, value)))).map(_.sequence).rethrow.void)

  override def mget(keys: IndexedSeq[Key]): Any =
    run(client.send(cmd.mget[Seq[Option[String]]](OneOrMoreKeys.unsafeFrom(keys.toList))).rethrow)

  override def lrange(key: Key, count: Int): Any =
    run(client.send(cmd.lrange[String](key, Index(0L), Index.unsafeFrom(count - 1L))).rethrow)

  override def hgetall(key: Key): Any = run(client.send(cmd.hgetall[Map[Key, String]](key)).rethrow)

  override def subscribe(channel: String, received: () => Unit): Unit = {
    val channels   = OneOrMoreKeys.unsafeFrom(List(Key.unsafeFrom(channel)))
    val subscribed = for {
      messages <- RedisSubscriber[IO].to(Host.unsafeFrom(node.host), Port.unsafeFrom(node.port), cmd.subscribe[String](channels))
      _        <- messages.foreach(_ => IO(received())).compile.drain.background
    } yield ()
    unsubscribe = run(subscribed.allocated)._2
  }

  override def publish(channel: Key, message: String, times: Int): Unit =
    run(List.fill(times)(channel).parTraverse_(channel => client.send(cmd.publish(channel, message)).rethrow))

  override def close(): Unit = run(unsubscribe >> release)
}

object LaserdiscDriver {

  def apply(resp3: Boolean, node: Server.Node): Driver = {
    implicit val runtime: IORuntime           = IORuntime.global
    val (host, port)                          = (Host.unsafeFrom(node.host), Port.unsafeFrom(node.port))
    val opened: Resource[IO, RedisClient[IO]] =
      if (resp3) RedisClient.resp3[IO].to(host, port) else RedisClient.resp2[IO].to(host, port)
    val (client, release) = opened.allocated.unsafeRunSync()
    new LaserdiscDriver(client, release, node)
  }
}
