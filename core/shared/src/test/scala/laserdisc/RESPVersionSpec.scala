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

import laserdisc.literals.*
import laserdisc.redis_6_2.*

import scala.annotation.nowarn
import scala.concurrent.duration.*

// a client sends a command that needs RESP3 only if it speaks RESP3, which its type says
final class RESPVersionSpec extends BaseSpec {
  private type Id[A] = A

  private implicit val idFunctor: Functor[Id] = new Functor[Id] {
    override final def map[A, B](fa: Id[A])(f: A => B): Id[B] = f(fa)
  }

  private implicit val noCommands: Handler.Aux[Id, Unit, EmptyTuple, EmptyTuple] = new Handler[Id, Unit, EmptyTuple] {
    override final type LOut = EmptyTuple
    override final def apply(env: Unit, in: EmptyTuple): EmptyTuple = EmptyTuple
  }

  // replies OK to each command
  private implicit def someCommands[A, T <: Tuple, O <: Tuple](
      implicit T: Handler.Aux[Id, Unit, T, O]
  ): Handler.Aux[Id, Unit, Protocol[A] *: T, Maybe[A] *: O] =
    new Handler[Id, Unit, Protocol[A] *: T] {
      override final type LOut = Maybe[A] *: O
      override final def apply(env: Unit, in: Protocol[A] *: T): Maybe[A] *: O = in match {
        case protocol *: rest => protocol.decodeReplies(Seq(Str("OK"))) *: T(env, rest)
      }
    }

  private final class Speaking[V <: RESPVersion] extends Client[Id, Unit] {
    override type Speaks = V
    override final def send[In <: Tuple, Out <: Tuple](in: In, timeout: FiniteDuration)(
        implicit @nowarn ev0: Supported[Speaks, In],
        ev1: Handler.Aux[Id, Unit, In, Out]
    ): Out = ev1((), in)
  }

  private val resp2: Client[Id, Unit] { type Speaks = RESPVersion.RESP2 } = new Speaking[RESPVersion.RESP2]
  private val resp3: Client[Id, Unit] { type Speaks = RESPVersion.RESP3 } = new Speaking[RESPVersion.RESP3]

  // a command that needs RESP3, with no name for the error: the tests of each Scala version name theirs
  private val only3 = Protocol("CLIENT", "TRACKING" :: "ON" :: Nil).asRESP3[Str, OK]
  private val ok    = Right(OK)
  locally(ok)

  test("a client that speaks RESP3 sends a command that needs RESP3, on its own, with others, in a tuple and in a transaction") {
    assertEquals(resp3.send(only3), OK)
    assertEquals(resp3.send(only3, 1.second), OK)
    assertEquals(resp3.send(set("a", 1), only3), (ok, ok))
    assert(compileErrors("implicitly[Supported[RESPVersion.RESP3, only3.type *: EmptyTuple]]").isEmpty)
    assert(compileErrors("resp3.send(multi(only3))").isEmpty)
  }

  test("a transaction needs RESP3 when any of its commands does, whichever it is") {
    val first = multi(only3, set("a", 1))
    val later = multi(set("a", 1), only3)
    implicitly[first.Needs =:= RESPVersion.RESP3]
    implicitly[later.Needs =:= RESPVersion.RESP3]
    val needs3: Protocol.Multi[Option[Maybe[OK]]] { type Needs = RESPVersion.RESP3 } = multi(only3)
    val either: Protocol.Multi[Option[Maybe[OK]]] { type Needs = RESPVersion }       = multi(set("a", 1))
    assertEquals((needs3.protocols ++ either.protocols).map(_.command), List("CLIENT", "SET"))
    // the type a transaction is given can't say it needs less than its commands do
    assert(compileErrors("val wrong: Protocol.Multi[Option[Maybe[OK]]] { type Needs = RESPVersion } = multi(only3)").nonEmpty)
    assert(
      compileErrors(
        "val wrong: Protocol.Multi[Option[(Maybe[OK], Maybe[OK])]] { type Needs = RESPVersion } = multi(set(\"a\", 1), only3)"
      ).nonEmpty
    )
    assert(
      compileErrors(
        "val wrong: Protocol.Multi[Option[Maybe[OK] *: EmptyTuple]] { type Needs = RESPVersion } = Protocol.multi(only3 *: EmptyTuple)"
      ).nonEmpty
    )
    assertEquals(first.protocols.map(_.command), List("CLIENT", "SET"))
    assertEquals(later.map(_ => 1).protocols.map(_.command), List("SET", "CLIENT"))
  }

  test("the error of a command that needs RESP3 says where it is in the send, from the 1st to the 111th and after") {
    val ordinals = List(0, 1, 2, 3, 10, 11, 12, 20, 21, 110, 111, 112).map(protocol.NeedsRESP3.message(Some("x"), _, 200))
    assertEquals(
      ordinals.map(_.split(", ")(1)),
      List(
        "the 1st",
        "the 2nd",
        "the 3rd",
        "the 4th",
        "the 11th",
        "the 12th",
        "the 13th",
        "the 21st",
        "the 22nd",
        "the 111th",
        "the 112th",
        "the 113th"
      )
        .map(_ + " command of this send")
    )
    assertEquals(protocol.NeedsRESP3.message(None, 0, 1).take(10), "A command ")
  }

  test("a client that speaks RESP2, or one whose protocol isn't known, sends every command that doesn't need RESP3") {
    def anyClient(client: Client[Id, Unit]): Maybe[OK] = client.send(set("a", 1))
    assertEquals(resp2.send(set("a", 1)), OK)
    assertEquals(anyClient(resp2), OK)
    assertEquals(anyClient(resp3), OK)
    assert(compileErrors("resp3.send(only3.map(_ => 1))").isEmpty)
    assert(compileErrors("resp2.send(multi(set(\"a\", 1)).map(_.isDefined))").isEmpty)
  }

  test("a client that doesn't speak RESP3 refuses a command that needs it, saying which, mapped or in a transaction too") {
    assume(isScala3, "Scala 2 reports it only when the code is fully compiled, which compileErrors doesn't do")
    val message = "needs RESP3: open the client with RedisClient.resp3, and take a RedisClient3 where you send it"
    // compileErrors can't show the command as written, as its code has no source of its own
    assert(compileErrors("resp2.send(only3)").contains(message), compileErrors("resp2.send(only3)"))
    assert(compileErrors("resp2.send(only3, 1.second)").contains(message))
    assert(compileErrors("resp2.send(set(\"a\", 1), only3)").contains(s", the 2nd command of this send, $message"))
    assert(compileErrors("implicitly[Supported[RESPVersion.RESP2, only3.type *: EmptyTuple]]").contains(s"A command $message"))
    assert(compileErrors("def anyOther(client: Client[Id, Unit]) = client.send(only3)").contains(message))
    assert(compileErrors("resp2.send(only3.map(_ => 1))").contains(message))
    assert(compileErrors("resp2.send(multi(set(\"a\", 1), only3))").contains(message))
    assert(compileErrors("resp2.send(multi(only3).map(_.isDefined))").contains(message))
  }

  test("tracking whose notices come on the same connection needs RESP3, and tracking that sends them to another doesn't") {
    val here = client.tracking(servertypes.trackingOptions.here.bcast)
    assertEquals(here.encode, Arr(Bulk("CLIENT"), Bulk("TRACKING"), Bulk("ON"), Bulk("BCAST")))
    assertEquals(resp3.send(here), OK)
    assertEquals(resp2.send(client.tracking(servertypes.trackingOptions.redirect(NonNegLong(7L)))), OK)
  }

  test("a client that doesn't speak RESP3 refuses tracking on the same connection") {
    assume(isScala3, "Scala 2 reports it only when the code is fully compiled, which compileErrors doesn't do")
    val refused = compileErrors("resp2.send(client.tracking(servertypes.trackingOptions.here))")
    assert(refused.contains("needs RESP3: open the client with RedisClient.resp3"), refused)
  }
}
