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

import cats.effect.std.Queue
import cats.effect.IO
import cats.syntax.foldable.*
import cats.syntax.traverse.*
import munit.CatsEffectSuite

import scala.concurrent.duration.*

final class Fs2ProtocolHandlerSpec extends CatsEffectSuite {
  private val num: Protocol[Long]   = Protocol("NUM", EmptyTuple).as[Num, Long]
  private val str: Protocol[String] = Protocol("STR", EmptyTuple).as[Str, String]

  test("The fs2 protocol handler queues the requests of a send together, in order, and collects their responses") {
    val handler =
      implicitly[RedisHandler.Aux[IO, Protocol[Long] *: Protocol[String] *: EmptyTuple, Maybe[Long] *: Maybe[String] *: EmptyTuple]]

    for {
      queue <- Queue.unbounded[IO, Batch[IO]]
      fiber <- handler((queue.offer(_)) -> 1.second, num *: str *: EmptyTuple).start
      batch <- queue.take
      _     <- batch.requests.traverse_(r => r.callback(r.protocol.decodeReplies(Seq(if (r.protocol eq num) Num(42L) else Str("ok")))))
      out   <- fiber.joinWithNever
    } yield {
      assertEquals(batch.requests.map(_.protocol.frames), Vector(Seq(Arr(Bulk("NUM"))), Seq(Arr(Bulk("STR")))))
      assertEquals(out, (Right(42L): Maybe[Long]) *: (Right("ok"): Maybe[String]) *: EmptyTuple)
    }
  }

  test("The fs2 protocol handler fails with RequestTimedOut and withdraws the requests when no response arrives in time") {
    val handler = implicitly[RedisHandler.Aux[IO, Protocol[Long] *: EmptyTuple, Maybe[Long] *: EmptyTuple]]

    for {
      queue     <- Queue.unbounded[IO, Batch[IO]]
      out       <- handler((queue.offer(_)) -> 50.millis, num *: EmptyTuple).attempt
      batch     <- queue.take
      canBeSent <- batch.claim.take
    } yield {
      assertEquals(out, Left(RequestTimedOut(num)))
      assert(!canBeSent, "a batch given up on should not be sent")
    }
  }

  test("The fs2 protocol handler names the first request without a response when it times out") {
    val handler =
      implicitly[RedisHandler.Aux[IO, Protocol[Long] *: Protocol[String] *: EmptyTuple, Maybe[Long] *: Maybe[String] *: EmptyTuple]]

    for {
      queue <- Queue.unbounded[IO, Batch[IO]]
      fiber <- handler((queue.offer(_)) -> 200.millis, num *: str *: EmptyTuple).attempt.start
      batch <- queue.take
      _     <- batch.claim.take
      first = batch.requests.head
      _   <- first.callback(first.protocol.decodeReplies(Seq(Num(42L))))
      out <- fiber.joinWithNever
    } yield assertEquals(out, Left(RequestTimedOut(str)))
  }

  test(
    "With a client's timer, the fs2 protocol handler fails with RequestTimedOut and withdraws the requests when no response arrives in time"
  ) {
    val handler = implicitly[RedisHandler.Aux[IO, Protocol[Long] *: EmptyTuple, Maybe[Long] *: EmptyTuple]]

    Timeouts[IO].use { timeouts =>
      for {
        queue     <- Queue.unbounded[IO, Batch[IO]]
        out       <- handler(new TimedOffer[IO](queue.offer(_), timeouts) -> 50.millis, num *: EmptyTuple).attempt
        batch     <- queue.take
        canBeSent <- batch.claim.take
      } yield {
        assertEquals(out, Left(RequestTimedOut(num)))
        assert(!canBeSent, "a batch given up on should not be sent")
      }
    }
  }

  test("With a client's timer, the fs2 protocol handler names the first request without a response when it times out") {
    val handler =
      implicitly[RedisHandler.Aux[IO, Protocol[Long] *: Protocol[String] *: EmptyTuple, Maybe[Long] *: Maybe[String] *: EmptyTuple]]

    Timeouts[IO].use { timeouts =>
      for {
        queue <- Queue.unbounded[IO, Batch[IO]]
        fiber <- handler(new TimedOffer[IO](queue.offer(_), timeouts) -> 200.millis, num *: str *: EmptyTuple).attempt.start
        batch <- queue.take
        _     <- batch.claim.take
        first = batch.requests.head
        _   <- first.callback(first.protocol.decodeReplies(Seq(Num(42L))))
        out <- fiber.joinWithNever
      } yield assertEquals(out, Left(RequestTimedOut(str)))
    }
  }

  test("With a client's timer, the fs2 protocol handler collects the responses that arrive in time, and leaves nothing to the timer") {
    val handler = implicitly[RedisHandler.Aux[IO, Protocol[Long] *: EmptyTuple, Maybe[Long] *: EmptyTuple]]

    Timeouts[IO].use { timeouts =>
      for {
        queue <- Queue.unbounded[IO, Batch[IO]]
        fiber <- handler(new TimedOffer[IO](queue.offer(_), timeouts) -> 100.millis, num *: EmptyTuple).start
        batch <- queue.take
        _     <- batch.requests.traverse_(r => r.callback(r.protocol.decodeReplies(Seq(Num(42L)))))
        out   <- fiber.joinWithNever
        _     <- IO.sleep(200.millis)
        kept  <- batch.claim.take
      } yield {
        assertEquals(out, (Right(42L): Maybe[Long]) *: EmptyTuple)
        assert(kept, "the timer gave up a send that was answered in time")
      }
    }
  }

  test("With a client's timer, the fs2 protocol handler times out a send whose offer returns after its time is up") {
    val handler = implicitly[RedisHandler.Aux[IO, Protocol[Long] *: EmptyTuple, Maybe[Long] *: EmptyTuple]]

    Timeouts[IO].use { timeouts =>
      for {
        queue <- Queue.unbounded[IO, Batch[IO]]
        out   <- handler(new TimedOffer[IO](b => IO.sleep(200.millis) >> queue.offer(b), timeouts) -> 50.millis, num *: EmptyTuple).attempt
        batch <- queue.take
        sent  <- batch.claim.take
      } yield {
        assertEquals(out, Left(RequestTimedOut(num)))
        assert(!sent, "a batch given up on should not be sent")
      }
    }
  }

  test("The fs2 protocol handler queues the requests of Protocols together, in order, and makes their result of the responses") {
    val handler = implicitly[RedisHandler.Aux[IO, Protocols[RESPVersion, List[Maybe[Long]]] *: EmptyTuple, List[Maybe[Long]] *: EmptyTuple]]
    val protocols = List(1L, 2L, 3L).traverse(n => Protocols(Protocol("NUM", n).as[Num, Long]))

    for {
      queue <- Queue.unbounded[IO, Batch[IO]]
      fiber <- handler((queue.offer(_)) -> 1.second, protocols *: EmptyTuple).start
      batch <- queue.take
      // answered last first, as the order they're answered in doesn't matter
      _   <- batch.requests.zipWithIndex.reverse.traverse_ { case (r, i) => r.callback(r.protocol.decodeReplies(Seq(Num(i + 1L)))) }
      out <- fiber.joinWithNever
    } yield {
      assertEquals(batch.requests.map(_.protocol.frames), Vector(1, 2, 3).map(n => Seq(Arr(Bulk("NUM"), Bulk(n.toString)))))
      assertEquals(out.head, List[Maybe[Long]](Right(1L), Right(2L), Right(3L)))
    }
  }

  test("The fs2 protocol handler gives Protocols without commands their value, queueing nothing") {
    val handler = implicitly[RedisHandler.Aux[IO, Protocols[Any, Int] *: EmptyTuple, Int *: EmptyTuple]]

    for {
      queue  <- Queue.unbounded[IO, Batch[IO]]
      out    <- handler((queue.offer(_)) -> 1.second, Protocols.pure(7) *: EmptyTuple)
      queued <- queue.size
    } yield {
      assertEquals(out.head, 7)
      assertEquals(queued, 0)
    }
  }

  test("With a client's timer, the fs2 protocol handler names the first command of Protocols without a response when it times out") {
    val handler = implicitly[
      RedisHandler.Aux[IO, Protocols[RESPVersion, (Maybe[Long], Maybe[String])] *: EmptyTuple, (Maybe[Long], Maybe[String]) *: EmptyTuple]
    ]

    Timeouts[IO].use { timeouts =>
      for {
        queue <- Queue.unbounded[IO, Batch[IO]]
        fiber <- handler(
          new TimedOffer[IO](queue.offer(_), timeouts) -> 200.millis,
          Protocols(num).zip(Protocols(str)) *: EmptyTuple
        ).attempt.start
        batch <- queue.take
        _     <- batch.claim.take
        first = batch.requests.head
        _   <- first.callback(first.protocol.decodeReplies(Seq(Num(42L))))
        out <- fiber.joinWithNever
      } yield assertEquals(out, Left(RequestTimedOut(str)))
    }
  }

  test("The fs2 protocol handler can be inferred correctly") {
    implicitly[
      RedisHandler.Aux[
        IO,
        Protocol[OK] *: EmptyTuple,
        Maybe[OK] *: EmptyTuple
      ]
    ]

    implicitly[
      Handler.Aux[
        IO,
        Env[IO],
        Protocol[OK] *: EmptyTuple,
        Maybe[OK] *: EmptyTuple
      ]
    ]

    implicitly[
      Handler.Aux[
        IO,
        Env[IO],
        // format: off
        Protocol[OK] *:
          Protocol[OK] *:
          Protocol[Option[PosInt]] *:
          Protocol[Option[PosInt]] *:
          EmptyTuple,
        Maybe[OK] *:
          Maybe[OK] *:
          Maybe[Option[PosInt]] *:
          Maybe[Option[PosInt]] *:
          EmptyTuple
        // format: on
      ]
    ]

    implicitly[
      Handler.Aux[
        IO,
        Env[IO],
        // format: off
        Protocol[OK] *:
          Protocol[OK] *:
          Protocol[OK] *:
          Protocol[OK] *:
          Protocol[OK] *:
          Protocol[OK] *:
          Protocol[OK] *:
          Protocol[OK] *:
          Protocol[OK] *:
          Protocol[OK] *:
          Protocol[OK] *:
          Protocol[OK] *:
          Protocol[Option[PosInt]] *:
          Protocol[Option[PosInt]] *:
          Protocol[Option[PosInt]] *:
          Protocol[Option[PosInt]] *:
          Protocol[Option[PosInt]] *:
          Protocol[Option[PosInt]] *:
          Protocol[Option[PosInt]] *:
          Protocol[Option[PosInt]] *:
          Protocol[Option[PosInt]] *:
          Protocol[Option[PosInt]] *:
          EmptyTuple,
        Maybe[OK] *:
          Maybe[OK] *:
          Maybe[OK] *:
          Maybe[OK] *:
          Maybe[OK] *:
          Maybe[OK] *:
          Maybe[OK] *:
          Maybe[OK] *:
          Maybe[OK] *:
          Maybe[OK] *:
          Maybe[OK] *:
          Maybe[OK] *:
          Maybe[Option[PosInt]] *:
          Maybe[Option[PosInt]] *:
          Maybe[Option[PosInt]] *:
          Maybe[Option[PosInt]] *:
          Maybe[Option[PosInt]] *:
          Maybe[Option[PosInt]] *:
          Maybe[Option[PosInt]] *:
          Maybe[Option[PosInt]] *:
          Maybe[Option[PosInt]] *:
          Maybe[Option[PosInt]] *:
          EmptyTuple
        // format: on
      ]
    ]
  }
}
