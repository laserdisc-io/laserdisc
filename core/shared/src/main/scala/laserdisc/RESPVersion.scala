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

import scala.annotation.nowarn

/** The protocol a client speaks with the server, as a type: RESP2, which every server speaks, or RESP3, from Redis 6. A command that only
  * works under RESP3 says so with its `Needs`, and only a client that speaks RESP3 sends it
  */
sealed trait RESPVersion {
  private[laserdisc] def number: String
}
object RESPVersion {
  sealed trait RESP2 extends RESPVersion
  case object RESP2  extends RESP2 { override private[laserdisc] final val number: String = "2" }

  sealed trait RESP3 extends RESPVersion
  case object RESP3  extends RESP3 { override private[laserdisc] final val number: String = "3" }
}

/** Proof that a client speaking `Speaks` can send each command of the tuple `In`, as the compiler sees them where they're sent: a client
  * that speaks RESP3 sends any command, and any other client every command but those that need RESP3. It's only for the compiler, so
  * there's one object of it, cast to the type asked for, and a send allocates none. When a command needs RESP3 and the client doesn't speak
  * it, the error names the command, as the server knows it and as it's written, and where it is in the send. A proof for some commands is
  * one for the same commands typed more widely, as widening a command can only lose what it needs, and a command that needs nothing is
  * supported
  */
sealed trait Supported[Speaks, +In]
object Supported extends protocol.SupportedInstances {

  /** The one object of every `Supported`: what the compiler finds refers to it */
  final val proof: Supported[Any, Any] = new Supported[Any, Any] {}

  // where laserdisc sends what it already knows is supported, without a search
  private[laserdisc] final def trusted[S, In]: Supported[S, In] = proof.asInstanceOf[Supported[S, In]]
}

/** What a transaction needs: RESP3 when any of its commands does, and otherwise any protocol */
sealed trait TransactionNeeds[In] { type Needs <: RESPVersion }
object TransactionNeeds extends LowerTransactionNeeds {
  type Aux[In, N <: RESPVersion] = TransactionNeeds[In] { type Needs = N }

  implicit final def resp3[In](implicit @nowarn some: SomeNeedRESP3[In]): Aux[In, RESPVersion.RESP3] =
    new TransactionNeeds[In] { type Needs = RESPVersion.RESP3 }
}
private[laserdisc] sealed trait LowerTransactionNeeds {
  implicit final def any[In]: TransactionNeeds.Aux[In, RESPVersion] = new TransactionNeeds[In] { type Needs = RESPVersion }
}

// a command of the tuple In needs RESP3
private[laserdisc] sealed trait SomeNeedRESP3[In]
private[laserdisc] object SomeNeedRESP3 extends LowerSomeNeedRESP3 {
  private[laserdisc] final val proof: SomeNeedRESP3[Any] = new SomeNeedRESP3[Any] {}

  implicit final def first[H <: Protocol[Any] { type Needs = RESPVersion.RESP3 }, T <: Tuple]: SomeNeedRESP3[H *: T] =
    proof.asInstanceOf[SomeNeedRESP3[H *: T]]
}
private[laserdisc] sealed trait LowerSomeNeedRESP3 {
  implicit final def later[H, T <: Tuple](implicit @nowarn rest: SomeNeedRESP3[T]): SomeNeedRESP3[H *: T] =
    SomeNeedRESP3.proof.asInstanceOf[SomeNeedRESP3[H *: T]]
}
