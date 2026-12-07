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

import laserdisc.redis_6_2.*

import scala.annotation.nowarn
import scala.concurrent.duration.*

final class ProtocolsSpec extends BaseSpec {
  private type Id[A] = A

  private implicit val idFunctor: Functor[Id] = new Functor[Id] {
    override final def map[A, B](fa: Id[A])(f: A => B): Id[B] = f(fa)
  }

  // ECHO replies with what it's given, and any other command fails
  private def reply(protocol: Protocol[Any]): Maybe[Any] = protocol match {
    case single: Protocol.Single[Any] @unchecked if single.command == "ECHO" => single.decodeReplies(Seq(single.parameters.head))
    case _                                                                   => protocol.decodeReplies(Seq(Err("ERR no")))
  }

  private implicit def sendsProtocols[N, A]: Handler.Aux[Id, Unit, Protocols[N, A] *: EmptyTuple, A *: EmptyTuple] =
    new Handler[Id, Unit, Protocols[N, A] *: EmptyTuple] {
      override final type LOut = A *: EmptyTuple
      override final def apply(env: Unit, in: Protocols[N, A] *: EmptyTuple): A *: EmptyTuple = {
        val replies = in.head.protocols.map(reply)
        in.head.results(replies) *: EmptyTuple
      }
    }

  private final class Speaking[V <: RESPVersion] extends Client[Id, Unit] {
    override type Speaks = V
    var timeouts: List[FiniteDuration] = Nil
    override final def send[In <: Tuple, Out <: Tuple](in: In, timeout: FiniteDuration)(
        implicit @nowarn ev0: Supported[Speaks, In],
        ev1: Handler.Aux[Id, Unit, In, Out]
    ): Out = {
      timeouts = timeouts :+ timeout
      ev1((), in)
    }
  }

  private def resp2: Speaking[RESPVersion.RESP2] = new Speaking[RESPVersion.RESP2]
  private def resp3: Speaking[RESPVersion.RESP3] = new Speaking[RESPVersion.RESP3]

  private def echo(s: String): Protocol.Single.Both[String]    = Protocol("ECHO", s).as[Bulk, String]
  private def echoed(s: String): Maybe[String]                 = Right(s)
  private def commands(protocols: Protocols[?, ?]): List[RESP] = protocols.protocols.toList.flatMap(_.frames)
  private def echoes(ss: String*): List[RESP]                  = ss.toList.map(s => Arr(Bulk("ECHO"), Bulk(s)))

  // a command that needs RESP3
  private val only3 = Protocol("CLIENT", "TRACKING" :: "ON" :: Nil).asRESP3[Str, OK]

  test("Protocols of one command sends it, giving its result, as sending it alone does") {
    val one = Protocols(echo("a"))
    assertEquals(commands(one), echoes("a"))
    assertEquals(resp2.send(one), "a")
    assertEquals(resp2.send(Protocols(get[String](Key("k")))).left.toOption, Some(Err("ERR no")))
  }

  test("map2 and zip send the left commands, then the right, and combine their results") {
    val both = Protocols(echo("a")).zip(Protocols(echo("b")).map(_.map(_.toUpperCase)))
    assertEquals(commands(both), echoes("a", "b"))
    assertEquals(resp2.send(both), echoed("a") -> echoed("B"))

    val joined = Protocols(echo("a")).map2(Protocols(echo("b"))) { (a, b) =>
      for {
        x <- a
        y <- b
      } yield x + y
    }
    assertEquals(resp2.send(joined), "ab")
  }

  test("traverse and sequence send a command for each element, in order, and give their results as a list") {
    val keys = List("a", "b", "c")
    assertEquals(commands(Protocols.traverse(keys)(k => Protocols(echo(k)))), echoes("a", "b", "c"))
    assertEquals(resp2.send(Protocols.traverse(keys)(k => Protocols(echo(k)))), keys.map(echoed))
    assertEquals(resp2.send(Protocols.sequence(Vector(Protocols(echo("x")), Protocols(echo("y"))))), List(echoed("x"), echoed("y")))
    assertEquals(commands(Protocols.traverse(List.empty[String])(k => Protocols(echo(k)))), Nil)
    assertEquals(resp2.send(Protocols.traverse(List.empty[String])(k => Protocols(echo(k)))), Nil)
  }

  test("pure sends nothing, giving its value, and combines with commands as they are") {
    assertEquals(commands(Protocols.pure(1)), Nil)
    assertEquals(resp2.send(Protocols.pure(1)), 1)
    assertEquals(resp2.send(Protocols.pure(1).zip(Protocols(echo("a")))), 1 -> echoed("a"))
  }

  test("Protocols send within the default timeout, or the one given") {
    val client = resp2
    client.send(Protocols(echo("a")))
    client.send(Protocols(echo("a")), 1.second)
    assertEquals(client.timeouts, List(20.seconds, 1.second))
  }

  test("A great many commands, nested deeply, are found and read without running out of stack") {
    val many = 100000
    val left = (1 until many).foldLeft(Protocols(echo("0")).map(_ => 0))((acc, i) => acc.map2(Protocols(echo(i.toString)))((n, _) => n + 1))
    val right = (1 until many).foldLeft(Protocols.pure(0): Protocols[RESPVersion, Int])((acc, i) =>
      Protocols(echo(i.toString)).map2(acc)((_, n) => n + 1)
    )
    val maps = (1 until many).foldLeft(Protocols(echo("0")).map(_ => 0))((acc, _) => acc.map(_ + 1))
    assertEquals(resp2.send(left), many - 1)
    assertEquals(left.protocols.length, many)
    assertEquals(resp2.send(right), many - 1)
    assertEquals(resp2.send(maps), many - 1)
    assertEquals(resp2.send(Protocols.traverse(0 until many)(i => Protocols(echo(i.toString)))).length, many)
  }

  test("Protocols need RESP3 when one of their commands does, and only a client that speaks RESP3 sends them") {
    val either: Protocols[RESPVersion, Maybe[String]]                   = Protocols(echo("a"))
    val needs3: Protocols[RESPVersion.RESP3, Maybe[OK]]                 = Protocols(only3)
    val mixed: Protocols[RESPVersion.RESP3, (Maybe[String], Maybe[OK])] = either.zip(needs3)
    val other: Protocols[RESPVersion.RESP3, (Maybe[OK], Maybe[String])] = needs3.zip(either)
    assert(compileErrors("val wrong: Protocols[RESPVersion, Maybe[OK]] = Protocols(only3)").nonEmpty)
    assertEquals(resp3.send(either), "a")
    assertEquals(resp3.send(mixed)._1, "a")
    assertEquals(commands(other), List(only3.encode, Arr(Bulk("ECHO"), Bulk("a"))))
    assertEquals(resp2.send(either), "a")
    def anyClient(client: Client[Id, Unit]): Maybe[String] = client.send(either)
    assertEquals(anyClient(resp3), "a")

    val message = "These commands need RESP3: open the client with RedisClient.resp3, and take a RedisClient3 where you send them"
    assert(compileErrors("resp2.send(needs3)").contains(message), compileErrors("resp2.send(needs3)"))
    assert(compileErrors("resp2.send(mixed, 1.second)").contains(message))
    assert(compileErrors("def anyOther(client: Client[Id, Unit]) = client.send(needs3)").contains(message))
  }
}
