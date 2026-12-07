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

import scala.annotation.implicitNotFound
import scala.collection.mutable

/** Commands to send together, as many as a program needs, such as one for each key of a list, and what to make of their replies: an `A`.
  * `Protocols(command)` is one command, giving its result as a [[Protocol]] sent alone does, a `Right` with its reply or a `Left` if it
  * failed; `map`, `map2`, `zip`, `traverse` and `sequence` combine them. Like a [[Protocol]], it's a description, which `send` on a client
  * sends, its commands together and in order.
  *
  * `N` is what the commands need: [[RESPVersion]] when they work under either protocol, or [[RESPVersion.RESP3]] when one only works under
  * RESP3, so that only a client speaking RESP3 sends them
  *
  * {{{
  * val values: Protocols[RESPVersion, List[Maybe[Option[String]]]] = Protocols.traverse(keys)(key => Protocols(get[String](key)))
  * }}}
  */
sealed abstract class Protocols[-N, +A] { self =>

  /** The same commands, what's made of their replies then turned into a `B` */
  final def map[B](f: A => B): Protocols[N, B] = new Protocols.Mapped(self, f)

  /** These commands, then those of `that`, what's made of the replies of each combined with `f`. They need what either does */
  final def map2[M <: N, B, C](that: Protocols[M, B])(f: (A, B) => C): Protocols[M, C] = new Protocols.Mapped2(self, that, f)

  /** These commands, then those of `that`, giving what's made of the replies of each, as a pair */
  final def zip[M <: N, B](that: Protocols[M, B]): Protocols[M, (A, B)] = map2(that)((_, _))

  // the commands, in the order they're sent, found once, as a client asks for them more than once
  private[laserdisc] final lazy val protocols: Vector[Protocol[Any]] = Protocols.protocolsOf(self)

  // what's made of the replies, the n-th command's in the n-th place
  private[laserdisc] final def results(replies: Int => Maybe[Any]): A = Protocols.resultsOf(self, replies)
}

object Protocols {

  /** One command, giving its result: a `Right` with its reply, or a `Left` if it failed. It needs what the command needs, as its type says:
    * RESP3 for a command that only works under RESP3, and either protocol otherwise
    */
  def apply[A](protocol: Protocol[A])(implicit needs: TransactionNeeds[protocol.type *: EmptyTuple]): Protocols[needs.Needs, Maybe[A]] =
    new One(protocol)

  /** No command, giving `a` */
  def pure[A](a: A): Protocols[Any, A] = new Pure(a)

  /** The commands of `f` for each of `as`, in order, giving what's made of the replies of each, as a list */
  def traverse[N, A, B](as: Iterable[A])(f: A => Protocols[N, B]): Protocols[N, List[B]] = new Each(as.iterator.map(f).toVector)

  /** The commands of each of `all`, in order, giving what's made of the replies of each, as a list */
  def sequence[N, A](all: Iterable[Protocols[N, A]]): Protocols[N, List[A]] = new Each(all.toVector)

  /** Proof that a client speaking `Speaks` can send commands that need `N`: a client that speaks RESP3 sends any, and any other client
    * those that work under either protocol
    */
  @implicitNotFound("These commands need RESP3: open the client with RedisClient.resp3, and take a RedisClient3 where you send them")
  sealed trait Sendable[Speaks, N]
  object Sendable {
    private final val proof: Sendable[Any, Any] = new Sendable[Any, Any] {}

    implicit final def sendable[S <: N, N]: Sendable[S, N] = proof.asInstanceOf[Sendable[S, N]]
  }

  private final class Pure[A](val a: A)                                         extends Protocols[Any, A]
  private final class One[A](val protocol: Protocol[A])                         extends Protocols[Any, Maybe[A]]
  private final class Mapped[N, A, B](val from: Protocols[N, A], val f: A => B) extends Protocols[N, B]
  private final class Mapped2[N, A, B, C](val left: Protocols[N, A], val right: Protocols[N, B], val f: (A, B) => C) extends Protocols[N, C]
  private final class Each[N, A](val all: Vector[Protocols[N, A]]) extends Protocols[N, List[A]]

  // below a node on the stack, which is applied to the values its parts left once they're all in
  private object Apply

  // the tree is walked with a stack of its own, left to right, as a long list makes it deep
  private def protocolsOf(root: Protocols[?, ?]): Vector[Protocol[Any]] = {
    val out   = Vector.newBuilder[Protocol[Any]]
    val stack = mutable.ArrayBuffer[Protocols[?, ?]](root)
    while (stack.nonEmpty) stack.remove(stack.length - 1) match {
      case one: One[?]               => out += one.protocol
      case map: Mapped[?, ?, ?]      => stack += map.from
      case map2: Mapped2[?, ?, ?, ?] =>
        stack += map2.right
        stack += map2.left
      case each: Each[?, ?] =>
        var i = each.all.length - 1
        while (i >= 0) {
          stack += each.all(i)
          i -= 1
        }
      case _: Pure[?] => ()
    }
    out.result()
  }

  // the tree is walked as protocolsOf does, a node's parts first, each leaving its value on values, then the node, below Apply, taking them
  private def resultsOf[A](root: Protocols[?, A], replies: Int => Maybe[Any]): A = {
    val stack       = mutable.ArrayBuffer[Any](root)
    val values      = mutable.ArrayBuffer.empty[Any]
    var n           = 0
    def last(): Any = values.remove(values.length - 1)
    while (stack.nonEmpty) stack.remove(stack.length - 1) match {
      case Apply =>
        stack.remove(stack.length - 1) match {
          case map: Mapped[?, ?, ?]      => values += map.f.asInstanceOf[Any => Any](last())
          case map2: Mapped2[?, ?, ?, ?] =>
            val right = last()
            values += map2.f.asInstanceOf[(Any, Any) => Any](last(), right)
          case each: Each[?, ?] =>
            var list: List[Any] = Nil
            var i               = each.all.length
            while (i > 0) {
              list = last() :: list
              i -= 1
            }
            values += list
          case _ => ()
        }
      case pure: Pure[?] => values += pure.a
      case _: One[?]     =>
        values += replies(n)
        n += 1
      case map: Mapped[?, ?, ?] =>
        stack += map
        stack += Apply
        stack += map.from
      case map2: Mapped2[?, ?, ?, ?] =>
        stack += map2
        stack += Apply
        stack += map2.right
        stack += map2.left
      case each: Each[?, ?] =>
        stack += each
        stack += Apply
        var i = each.all.length - 1
        while (i >= 0) {
          stack += each.all(i)
          i -= 1
        }
      case _ => ()
    }
    last().asInstanceOf[A]
  }
}
