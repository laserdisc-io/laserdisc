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

import cats.effect.{IO, Ref}
import munit.CatsEffectSuite

import scala.concurrent.duration.*

final class TimeoutsSpec extends CatsEffectSuite {
  // what's run, in order, each with how long after the start it ran
  private def ran(log: Ref[IO, Vector[(String, FiniteDuration)]], start: FiniteDuration)(name: String) =
    IO.monotonic.flatMap(now => log.update(_ :+ (name -> (now - start))))

  test("what's registered runs at its deadline, earliest first") {
    Timeouts[IO].use { timeouts =>
      for {
        log   <- IO.ref(Vector.empty[(String, FiniteDuration)])
        start <- IO.monotonic
        note = ran(log, start)(_)
        _    <- timeouts.at(start + 200.millis, note("later"))
        _    <- timeouts.at(start + 100.millis, note("sooner"))
        _    <- IO.sleep(400.millis)
        done <- log.get
      } yield {
        assertEquals(done.map(_._1), Vector("sooner", "later"))
        assert(done.head._2 >= 100.millis && done(1)._2 >= 200.millis, done.toString)
      }
    }
  }

  test("an earlier deadline wakes the timer while it sleeps until a later one") {
    Timeouts.timer[IO].use { timeouts =>
      for {
        log   <- IO.ref(Vector.empty[(String, FiniteDuration)])
        start <- IO.monotonic
        note = ran(log, start)(_)
        _    <- timeouts.at(start + 10.seconds, note("much later"))
        _    <- IO.sleep(50.millis)
        _    <- timeouts.at(start + 100.millis, note("sooner"))
        _    <- IO.sleep(400.millis)
        done <- log.get
      } yield assertEquals(done.map(_._1), Vector("sooner"))
    }
  }

  test("what's taken back before its deadline doesn't run") {
    Timeouts[IO].use { timeouts =>
      for {
        log   <- IO.ref(Vector.empty[(String, FiniteDuration)])
        start <- IO.monotonic
        note = ran(log, start)(_)
        takeBack <- timeouts.at(start + 100.millis, note("taken back"))
        _        <- timeouts.at(start + 150.millis, note("kept"))
        _        <- takeBack
        _        <- IO.sleep(300.millis)
        done     <- log.get
      } yield assertEquals(done.map(_._1), Vector("kept"))
    }
  }

  test("a deadline already passed runs at once, and one that fails doesn't stop the others") {
    Timeouts[IO].use { timeouts =>
      for {
        log   <- IO.ref(Vector.empty[(String, FiniteDuration)])
        start <- IO.monotonic
        note = ran(log, start)(_)
        _    <- timeouts.at(start - 1.second, IO.raiseError(new Exception("boom")))
        _    <- timeouts.at(start, note("passed"))
        _    <- timeouts.at(start + 50.millis, note("next"))
        _    <- IO.sleep(200.millis)
        done <- log.get
      } yield assertEquals(done.map(_._1), Vector("passed", "next"))
    }
  }
}
