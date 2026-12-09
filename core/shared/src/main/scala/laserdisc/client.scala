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

import scala.annotation.{implicitNotFound, nowarn}
import scala.concurrent.duration.*

trait ClientBase[F[_], Env] {

  /** The protocol the client speaks, which decides the commands it sends: one that speaks RESP3 sends any, and any other client every
    * command but those that need RESP3
    */
  type Speaks <: RESPVersion

  /** How long a send waits for its replies, unless given another timeout: 20 seconds */
  def defaultTimeout: FiniteDuration = 20.seconds

  /** Sends the commands of the tuple `in` together, giving each one's result in a tuple of the same size: a `Right` with its reply, or a
    * `Left` if it failed. The send fails with `RequestTimedOut` when the replies haven't all come within `timeout`
    */
  def send[In <: Tuple, Out <: Tuple](in: In, timeout: FiniteDuration)(
      implicit ev0: Supported[Speaks, In],
      ev1: Handler.Aux[F, Env, In, Out]
  ): F[Out]

  /** Sends the commands of the tuple `in` together, within [[defaultTimeout]] */
  final def send[In <: Tuple, Out <: Tuple](
      in: In
  )(implicit ev0: Supported[Speaks, In], ev1: Handler.Aux[F, Env, In, Out]): F[Out] =
    send(in, defaultTimeout)

  /** Sends one command, giving a `Right` with its reply, or a `Left` if it failed, within `timeout` */
  final def send[A1](protocolA1: Protocol[A1], timeout: FiniteDuration)(
      implicit F: Functor[F],
      ev0: Supported[Speaks, protocolA1.type *: EmptyTuple],
      ev1: Handler.Aux[F, Env, Protocol[A1] *: EmptyTuple, Maybe[A1] *: EmptyTuple]
  ): F[Maybe[A1]] = F.map(send(protocolA1 *: EmptyTuple, timeout))(_.head)

  /** Sends one command, within [[defaultTimeout]] */
  final def send[A1](protocolA1: Protocol[A1])(
      implicit F: Functor[F],
      ev0: Supported[Speaks, protocolA1.type *: EmptyTuple],
      ev1: Handler.Aux[F, Env, Protocol[A1] *: EmptyTuple, Maybe[A1] *: EmptyTuple]
  ): F[Maybe[A1]] = send(protocolA1, defaultTimeout)

  /** Sends the commands of `protocols` together, giving what's made of their replies, within `timeout`. The send fails with
    * `RequestTimedOut` when the replies haven't all come within `timeout`
    */
  final def send[N, A](protocols: Protocols[N, A], timeout: FiniteDuration)(
      implicit F: Functor[F],
      @nowarn ev0: Protocols.Sendable[Speaks, N],
      ev1: Handler.Aux[F, Env, Protocols[N, A] *: EmptyTuple, A *: EmptyTuple]
  ): F[A] =
    // what the commands need is checked by Sendable, so there's no proof to pass on
    F.map(send(protocols *: EmptyTuple, timeout)(using Supported.trusted, ev1))(_.head)

  /** Sends the commands of `protocols` together, within [[defaultTimeout]] */
  final def send[N, A](protocols: Protocols[N, A])(
      implicit F: Functor[F],
      ev0: Protocols.Sendable[Speaks, N],
      ev1: Handler.Aux[F, Env, Protocols[N, A] *: EmptyTuple, A *: EmptyTuple]
  ): F[A] = send(protocols, defaultTimeout)

  /** Runs the loop, sending each of its commands once the previous reply is in, as a stream of the values they give. Each command has
    * `timeout`, as a `send` does
    */
  final def stream[S[_], A](loop: Loop[A], timeout: FiniteDuration)(
      implicit F: Functor[F],
      U: Unfold[F, S],
      ev: Handler.Aux[F, Env, Protocol[Loop.Step[A]] *: EmptyTuple, Maybe[Loop.Step[A]] *: EmptyTuple]
  ): S[A] =
    // a loop's commands are typed as plain commands, which need nothing, so there's no proof to pass on
    U.unfold(loop.first)(command => F.map(send(command, timeout)(using F, Supported.trusted, ev))(_.map(step => step.values -> step.next)))
  final def stream[S[_], A](loop: Loop[A])(
      implicit F: Functor[F],
      U: Unfold[F, S],
      ev: Handler.Aux[F, Env, Protocol[Loop.Step[A]] *: EmptyTuple, Maybe[Loop.Step[A]] *: EmptyTuple]
  ): S[A] = stream(loop, defaultTimeout)
}

trait Client[F[_], Env] extends ClientBase[F, Env] with ClientExt[F, Env]

trait Handler[F[_], Env, In <: Tuple] {
  type LOut <: Tuple

  def apply(env: Env, in: In): F[LOut]
}

object Handler {
  @implicitNotFound(
    """Cannot derive Handler[${F}, ${Env}, ${In}] { type LOut = ${LOut0} }

This could depend on many things but most likely:
  - ${In} is not a Tuple of only laserdisc.Protocol types
  - deriving this Handler requires other type classes to be available in implicit scope

Try running scalac with -Xlog-implicits (or https://github.com/tek/splain)
"""
  ) type Aux[F[_], Env, In <: Tuple, LOut0 <: Tuple] = Handler[F, Env, In] { type LOut = LOut0 }
}
