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

import scala.annotation.nowarn

/** A command, or a transaction of commands, to send with a client, whose reply is read as an `A`. A version's import, such as
  * `laserdisc.redis_8_10`, has its commands
  */
// covariant, so that a later version of a command can reply with more
sealed trait Protocol[+A] { self =>

  /** The protocol the command needs: [[RESPVersion]], for either, as most commands work on both RESP2 and RESP3, or [[RESPVersion.RESP3]],
    * so that only a client speaking RESP3 sends it. Left abstract, as where a command's type is only `Protocol[A]`, it may be either
    */
  type Needs <: RESPVersion

  /** What is sent to Redis, which replies to each one */
  private[laserdisc] def frames: Seq[RESP]

  /** Reads the replies to [[frames]], one for each, as a client speaking `version` gets them */
  private[laserdisc] def decodeReplies(replies: Seq[RESP], version: RESPVersion): Maybe[A]

  // as a client speaking RESP2 gets them
  private[laserdisc] final def decodeReplies(replies: Seq[RESP]): Maybe[A] = decodeReplies(replies, RESPVersion.RESP2)

  /** The same command, its reply read as a `B`, needing what it did. `N` is always `Needs`: written as a type parameter, so that Scala 2.12
    * can map a command that isn't a stable value
    */
  def map[B, N >: Needs <: Needs](f: A => B): Protocol[B] { type Needs = N }
}

object Protocol {

  // the lines of text a command's HELP subcommand replies with
  private[protocol] final def help(command: String): Single[Seq[String]] = Protocol(command, "HELP").as[Arr.Of[Str], Seq[String]]

  /** A single command: its name, its parameters and how its reply is read */
  sealed trait Single[+A] extends Protocol[A] { self =>
    def command: String
    def parameters: Seq[Bulk]

    /** Reads the reply as a client speaking RESP2 gets it */
    def decodeRESP2(resp: RESP): Maybe[A]

    /** Reads the reply as a client speaking RESP3 gets it: as [[decodeRESP2]] does, unless the command replies differently under RESP3 */
    def decodeRESP3(resp: RESP): Maybe[A] = decodeRESP2(resp)

    /** Reads the reply as a client speaking `version` gets it */
    final def decode(resp: RESP, version: RESPVersion): Maybe[A] = version match {
      case _: RESPVersion.RESP3 => decodeRESP3(resp)
      case _                    => decodeRESP2(resp)
    }

    final def encode: RESP = Arr(Bulk(command), parameters*)

    override private[laserdisc] final def frames: Seq[RESP]                                                 = Seq(encode)
    override private[laserdisc] final def decodeReplies(replies: Seq[RESP], version: RESPVersion): Maybe[A] =
      decode(replies.head, version)

    override final def map[B, N >: Needs <: Needs](f: A => B): Single.Aux[B, N] =
      new Single[B] {
        override type Needs = N
        override def command: String                   = self.command
        override def parameters: Seq[Bulk]             = self.parameters
        override def decodeRESP2(resp: RESP): Maybe[B] = self.decodeRESP2(resp).map(f(_))
        override def decodeRESP3(resp: RESP): Maybe[B] = self.decodeRESP3(resp).map(f(_))
      }

    // the same command, with the parameter at index set to value
    private[protocol] final def withParameter(index: Int, value: String): Single.Aux[A, self.Needs] =
      new Single[A] {
        override type Needs = self.Needs
        override val command: String                   = self.command
        override val parameters: Seq[Bulk]             = self.parameters.updated(index, Bulk(value))
        override def decodeRESP2(resp: RESP): Maybe[A] = self.decodeRESP2(resp)
        override def decodeRESP3(resp: RESP): Maybe[A] = self.decodeRESP3(resp)
      }

    override final def toString: String = s"Protocol($command)"
  }

  object Single {

    /** A command that works under either protocol, RESP2 or RESP3, as `as` makes */
    final type Both[+A] = Single[A] { type Needs = RESPVersion }

    /** A command that only works under RESP3, as `asRESP3` makes */
    final type RESP3[+A] = Single[A] { type Needs = RESPVersion.RESP3 }

    /** A command that needs `N` */
    final type Aux[+A, N] = Single[A] { type Needs = N }

    /** How a command that works with either protocol, but replies differently under RESP3, is read there: after `as`, which says how it's
      * read under RESP2, `whenRESP3` gives the RESP3 reply kind, or a reader, as in `whenRESP3(using reader)`
      *
      * {{{
      * Protocol("HGETALL", key).as[Arr.OfPairs[Bulk, Bulk], Map[Key, String]].whenRESP3[Dict.Of[Bulk, Bulk]]
      * }}}
      */
    implicit final class WhenRESP3[A](private val single: Single.Both[A]) {

      /** The same command, its reply read from the RESP3 reply kind `B` when the client speaks RESP3 */
      def whenRESP3[B](implicit R: RESPRead.Aux[B, A]): Single.Both[A] = {
        val s = single
        new Single[A] {
          override type Needs = RESPVersion
          override val command: String                   = s.command
          override val parameters: Seq[Bulk]             = s.parameters
          override def decodeRESP2(resp: RESP): Maybe[A] = s.decodeRESP2(resp)
          override def decodeRESP3(resp: RESP): Maybe[A] = R.read(resp)
        }
      }
    }
  }

  /** A transaction: MULTI, then its [[Single]] commands, then EXEC. Redis replies QUEUED to each command, and EXEC's reply holds their
    * results
    */
  sealed trait Multi[+A] extends Protocol[A] { self =>
    def protocols: List[Single[Any]]

    override final def map[B, N >: Needs <: Needs](f: A => B): Multi[B] { type Needs = N } =
      new Multi[B] {
        override type Needs = N
        override def protocols: List[Single[Any]] = self.protocols

        override private[laserdisc] def frames: Seq[RESP]                                                 = self.frames
        override private[laserdisc] def decodeReplies(replies: Seq[RESP], version: RESPVersion): Maybe[B] =
          self.decodeReplies(replies, version).map(f(_))
      }

    override final def toString: String = s"Protocol(MULTI ${protocols.map(_.command).mkString(" ")} EXEC)"

    // the same transaction, needing N: what its commands need, as found where it was built from them
    private[protocol] final def needing[N <: RESPVersion]: Multi[A] { type Needs = N } =
      new Multi[A] {
        override type Needs = N
        override def protocols: List[Single[Any]] = self.protocols

        override private[laserdisc] def frames: Seq[RESP]                                                 = self.frames
        override private[laserdisc] def decodeReplies(replies: Seq[RESP], version: RESPVersion): Maybe[A] =
          self.decodeReplies(replies, version)
      }
  }

  sealed abstract class PartiallyAppliedProtocol[L: RESPParamWrite](
      private final val command: String,
      private final val l: L
  ) { self =>

    /** The command, with its reply read as a `B`: a command can only be made for a reply there's a way to read. To read it some other way,
      * pass a reader, as in `as(using reader)`.
      *
      * @tparam A
      *   The kind of reply the server sends, such as [[Bulk]] or [[Num]]
      * @tparam B
      *   The type to read it as
      */
    final def as[A, B](implicit R: RESPRead.Aux[A, B]): Single.Both[B] =
      new Single[B] {
        override type Needs = RESPVersion
        override final val command: String                   = self.command
        override final val parameters: Seq[Bulk]             = RESPParamWrite[L].write(l)
        override final def decodeRESP2(resp: RESP): Maybe[B] = R.read(resp)
      }

    /** As `as`, for a command that only works under RESP3: only a client that speaks RESP3 sends it */
    final def asRESP3[A, B](implicit R: RESPRead.Aux[A, B]): Single.RESP3[B] =
      new Single[B] {
        override type Needs = RESPVersion.RESP3
        override final val command: String                   = self.command
        override final val parameters: Seq[Bulk]             = RESPParamWrite[L].write(l)
        override final def decodeRESP2(resp: RESP): Maybe[B] = R.read(resp)
      }
  }

  /** Reads the results of a tuple of [[Single]] commands, one for each, into a tuple of the same size */
  sealed trait MultiResults[In <: Tuple] {
    type Out <: Tuple

    def protocols(in: In): List[Single[Any]]
    def read(in: In, results: List[RESP], version: RESPVersion): Out
  }

  object MultiResults {
    final type Aux[In <: Tuple, Out0 <: Tuple] = MultiResults[In] { type Out = Out0 }

    implicit final val emptyMultiResults: MultiResults.Aux[EmptyTuple, EmptyTuple] =
      new MultiResults[EmptyTuple] {
        override final type Out = EmptyTuple
        override final def protocols(in: EmptyTuple): List[Single[Any]]                                = Nil
        override final def read(in: EmptyTuple, results: List[RESP], version: RESPVersion): EmptyTuple = EmptyTuple
      }

    // any single command, also one whose type says the protocol it needs
    implicit final def consMultiResults[H, A, T <: Tuple, TOut <: Tuple](
        implicit H: H <:< Single[A],
        T: MultiResults.Aux[T, TOut]
    ): MultiResults.Aux[H *: T, Maybe[A] *: TOut] =
      new MultiResults[H *: T] {
        override final type Out = Maybe[A] *: TOut
        override final def protocols(in: H *: T): List[Single[Any]] =
          in match { case protocol *: rest => H(protocol) :: T.protocols(rest) }
        override final def read(in: H *: T, results: List[RESP], version: RESPVersion): Maybe[A] *: TOut =
          in match { case protocol *: rest => H(protocol).decode(results.head, version) *: T.read(rest, results.tail, version) }
      }
  }

  /** A transaction of the commands in `in`, a tuple of one or more [[Single]] commands: MULTI, the commands, then EXEC. It's read as `None`
    * when a watched key changed and nothing ran, and otherwise as a tuple of each command's result. It needs RESP3 when one of its commands
    * does.
    */
  final def multi[In <: NonEmptyTuple, Out <: Tuple, N <: RESPVersion](in: In)(
      implicit M: MultiResults.Aux[In, Out],
      @nowarn needs: TransactionNeeds.Aux[In, N]
  ): Multi[Option[Out]] { type Needs = N } =
    new Multi[Option[Out]] {
      override type Needs = N
      override final val protocols: List[Single[Any]] = M.protocols(in)

      private def decodeExec(resp: RESP, version: RESPVersion): Maybe[Option[Out]] = resp match {
        case Arr(results) if results.size == protocols.size => Right(Some(M.read(in, results, version)))
        case NilArr if version == RESPVersion.RESP2         => Right(None)
        case NullReply if version == RESPVersion.RESP3      => Right(None)
        case err: Err                                       => Left(err)
        case other => Left(RESPDecErr(s"Expected the results of ${protocols.size} commands but got: ${RESPDecErr.shown(other)}"))
      }

      override private[laserdisc] final val frames: Seq[RESP] = (Arr(Bulk("MULTI")) :: protocols.map(_.encode)) :+ Arr(Bulk("EXEC"))

      // when Redis rejects a command, EXEC fails without saying why: the rejection is more useful
      override private[laserdisc] final def decodeReplies(replies: Seq[RESP], version: RESPVersion): Maybe[Option[Out]] =
        replies.init.collectFirst { case err: Err => err }.fold(decodeExec(replies.last, version))(Left(_))
    }

  /** Starts a command of your own, named `cmd`, with the parameters `l`, which a [[RESPParamWrite]] writes as the strings the server gets.
    * Finish it with `as[A, B]`, to read its reply as a `B`, or with `as(using reader)`. For a transaction, see [[multi]].
    *
    * {{{
    * val echo: Protocol[String] = Protocol("ECHO", "hello").as[Bulk, String]
    * }}}
    */
  final def apply[L: RESPParamWrite](cmd: String, l: L): PartiallyAppliedProtocol[L] = new PartiallyAppliedProtocol(cmd, l) {}
}
