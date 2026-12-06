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
package protocol

import Protocol.Single

trait ConnectionBaseP extends Features {
  override private[laserdisc] def supported: List[String] =
    super.supported ++ List(
      "ECHO",
      "HELLO: SETNAME",
      "PING"
    )

  private implicit final val pongRead: Read[Str, PONG] = Read.instance {
    case Str(pong) if pong == PONG.value => Right(PONG)
    case Str(other)                      => Left(RESPDecErr(s"Wrong PONG encoding: was ${RESPDecErr.shown(other)}"))
  }

  final def echo[A: Show: Read[Bulk, _]](message: A): Single[A] = Protocol("ECHO", message).as[Bulk, A]

  /** What the server says about itself and this connection, optionally naming the connection first. It asks for the protocol the client
    * speaks, RESP2 or RESP3
    */
  val hello: Single[ServerInspection.HelloCore]                       = helloWith(Nil, helloCore)
  def hello(name: ConnectionName): Single[ServerInspection.HelloCore] = helloWith(List("SETNAME", name.value), helloCore)

  private final lazy val helloCore = ServerInspection.helloCore

  protected final def helloWith[H](params: List[String], read: RecordRead[H]): Single[H] =
    Protocol("HELLO", "2" :: params).as(using RESPRead.instance(read)).whenRESP3(using RESPRead.instance(read.resp3))

  final val ping: Single[PONG]                                  = Protocol("PING", EmptyTuple).as[Str, PONG]
  final def ping[A: Show: Read[Bulk, _]](message: A): Single[A] = Protocol("PING", message).as[Bulk, A]
}

trait ConnectionSwapDbP extends Features {
  override private[laserdisc] def supported: List[String] = super.supported ++ List("SWAPDB")

  final def swapdb(index1: DbIndex, index2: DbIndex): Single[OK] = Protocol("SWAPDB", index1 :: index2 :: Nil).as[Str, OK]
}

/** HELLO with the server's modules: Redis 6.2 */
trait ConnectionHello6_2P extends ConnectionBaseP {
  import ServerInspection.Hello6_2

  private final lazy val read6_2 = ServerInspection.hello6_2

  override val hello: Single[Hello6_2]                       = helloWith(Nil, read6_2)
  override def hello(name: ConnectionName): Single[Hello6_2] = helloWith(List("SETNAME", name.value), read6_2)
}

/** HELLO with each module's path and arguments: Redis 7.0 */
trait ConnectionHello7_0P extends ConnectionHello6_2P {
  import ServerInspection.Hello7_0

  private final lazy val read7_0 = ServerInspection.hello7_0

  override val hello: Single[Hello7_0]                       = helloWith(Nil, read7_0)
  override def hello(name: ConnectionName): Single[Hello7_0] = helloWith(List("SETNAME", name.value), read7_0)
}

trait ConnectionP extends ConnectionBaseP with ConnectionSwapDbP with ConnectionHello7_0P
