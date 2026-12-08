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

package laserdisc
package fs2
package bench

import cats.effect.{Deferred, IO}
import cats.effect.std.Queue
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import org.openjdk.jmh.annotations.*

import scala.concurrent.duration.*

/** Sends per second with no network, where callers sharing a client hand their sends to one fiber standing for the connection, which
  * answers all those waiting at once, as a connection does when their replies come in together. With `path` cats-effect, a send is only a
  * Deferred handed over and completed: the most a client built on Cats Effect can do. With laserdisc, it goes through the client's handler
  * and the connection's queue, as a send does, without writing or reading RESP
  */
@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.Throughput))
@Fork(1)
@Warmup(iterations = 3, time = 2)
@Measurement(iterations = 5, time = 2)
class FloorBench {
  import FloorBench.*

  @Param(Array("1", "16", "256"))
  var callers: Int = 0

  @Param(Array("cats-effect", "laserdisc"))
  var path: String = ""

  private var send: IO[Unit] = null
  private var stop: IO[Unit] = null

  @Setup
  def setup(): Unit = {
    // the send to make, and what stops the connection
    val started: IO[(IO[Unit], IO[Unit])] = path match {
      case "cats-effect" =>
        Queue.unbounded[IO, Deferred[IO, Unit]].flatMap { queue =>
          // takes every send waiting and answers each
          val connection = (queue.take, queue.tryTakeN(None)).flatMapN((first, rest) => (first :: rest).traverse_(_.complete(())))
          connection.foreverM.start.map(fiber => Deferred[IO, Unit].flatMap(answer => queue.offer(answer) >> answer.get) -> fiber.cancel)
        }
      case _ =>
        Waiting[IO](1024).flatMap { queue =>
          // takes every batch queued and answers each of its commands, then gives back what it didn't take, as a connection does
          val answered = (batch: Batch[IO]) => batch.requests.traverse_(request => request.callback(request.protocol.decodeReplies(Reply)))
          val connection =
            queue.takeQueued.flatMap(_.traverse_(batch => batch.claim.take.flatMap(answered(batch).whenA(_)))) >> queue.giveBack
          val handler = implicitly[RedisHandler.Aux[IO, Protocol[Long] *: EmptyTuple, Maybe[Long] *: EmptyTuple]]
          val offer   = new TimedOffer[IO](queue.offer)
          connection.foreverM.start.map(fiber => handler(offer -> 1.second, num *: EmptyTuple).void -> fiber.cancel)
        }
    }
    val (sending, stopping) = started.unsafeRunSync()
    send = sending
    stop = stopping
  }

  @TearDown
  def tearDown(): Unit = stop.unsafeRunSync()

  @Benchmark
  @OperationsPerInvocation(FloorBench.Sends)
  def sends(): Unit = List.fill(callers)(send.replicateA_(Sends / callers)).parSequence_.unsafeRunSync()
}

object FloorBench {

  // how many sends each run of the benchmark makes, split between the callers
  final val Sends = 2048

  private val num: Protocol[Long] = Protocol("NUM", EmptyTuple).as[Num, Long]
  private val Reply: Seq[RESP]    = Seq(Num(1L))
}
