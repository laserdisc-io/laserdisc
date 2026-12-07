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

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.foldable.*
import org.openjdk.jmh.annotations.*

import scala.concurrent.duration.*

/** Sends per second through the client's handler alone, with no connection: each send's commands are answered as soon as they're queued,
  * and the client's timer keeps the timeouts
  */
@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.Throughput))
@Fork(1)
@Warmup(iterations = 3, time = 2)
@Measurement(iterations = 5, time = 2)
class HandlerBench {
  import HandlerBench.*

  private var offer: TimedOffer[IO]         = null
  private var release: IO[Unit]             = null
  private val answer: Batch[IO] => IO[Unit] =
    _.requests.traverse_(request => request.callback(request.protocol.decodeReplies(Reply)))

  @Setup
  def open(): Unit = {
    val (timeouts, close) = Timeouts[IO].allocated.unsafeRunSync()
    offer = new TimedOffer[IO](answer, timeouts)
    release = close
  }

  @TearDown
  def close(): Unit = release.unsafeRunSync()

  private def sends[In <: Tuple, Out <: Tuple](in: In)(implicit handler: RedisHandler.Aux[IO, In, Out]): Unit =
    handler(offer -> 1.second, in).replicateA_(Sends).unsafeRunSync()

  @Benchmark
  @OperationsPerInvocation(HandlerBench.Sends)
  def one(): Unit = sends(num *: EmptyTuple)

  @Benchmark
  @OperationsPerInvocation(HandlerBench.Sends)
  def two(): Unit = sends(num *: num *: EmptyTuple)

  @Benchmark
  @OperationsPerInvocation(HandlerBench.Sends)
  def twenty(): Unit =
    sends(
      num *: num *: num *: num *: num *: num *: num *: num *: num *: num *: num *: num *: num *: num *: num *: num *: num *: num *: num *:
        num *: EmptyTuple
    )
}

object HandlerBench {

  final val Sends = 1000

  private val num: Protocol[Long] = Protocol("NUM", EmptyTuple).as[Num, Long]
  private val Reply: Seq[RESP]    = Seq(Num(1L))
}
