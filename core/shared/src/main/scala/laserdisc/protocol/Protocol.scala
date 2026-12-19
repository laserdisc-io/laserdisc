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

  // the command, when it's sent across slots
  private[laserdisc] def inParts: Option[Protocol.Single.AcrossSlots[A]] = None

  // one of its parts, when it's sent across slots, as it's sent
  private[laserdisc] def asPart(part: Protocol.Single[RESP]): Protocol[RESP] = part

  // the command in a transaction after `before`, read as the command is: for one that has to come right after `before`, which applies only
  // to the command after it, as CLIENT CACHING, while something else that does the same, as ASKING, has to come before both. A transaction
  // keeps both until EXEC. Only a single command can be
  private[laserdisc] def inTransactionAfter(@nowarn before: Protocol.Single[Any]): Option[Protocol.Multi[A]] = None

  // a cached command, as a transaction of its CLIENT CACHING and the command: none for any other
  private[laserdisc] def cachedInTransaction: Option[Protocol.Multi[A]] = None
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

    // a command the server refused to queue, as one whose slot moved, says more than EXEC's refusal. The server can queue `before` and
    // refuse it only once EXEC runs it, as CLIENT CACHING without tracking: its result is read first, and its refusal is the result
    override private[laserdisc] final def inTransactionAfter(before: Single[Any]): Option[Multi[A]] =
      Some(new Multi[A] {
        override type Needs = self.Needs
        override final val protocols: List[Single[Any]] = List(before, self)

        override private[laserdisc] final val frames: Seq[RESP] = List(Arr(Bulk("MULTI")), before.encode, self.encode, Arr(Bulk("EXEC")))

        override private[laserdisc] final def decodeReplies(replies: Seq[RESP], version: RESPVersion): Maybe[A] =
          replies.init
            .collectFirst { case err: Err => err }
            .fold[Maybe[A]](replies.last match {
              case Arr(first :: reply :: Nil) => before.decode(first, version).flatMap(_ => self.decode(reply, version))
              case err: Err                   => Left(err)
              case other                      => Left(RESPDecErr(s"Expected the results of 2 commands but got: ${RESPDecErr.shown(other)}"))
            })(Left(_))
      })

    override def map[B, N >: Needs <: Needs](f: A => B): Single.Aux[B, N] =
      new Single[B] {
        override type Needs = N
        override def command: String                   = self.command
        override def parameters: Seq[Bulk]             = self.parameters
        override def decodeRESP2(resp: RESP): Maybe[B] = self.decodeRESP2(resp).map(f(_))
        override def decodeRESP3(resp: RESP): Maybe[B] = self.decodeRESP3(resp).map(f(_))
      }

    // the same command, read-only, for one built by a helper rather than with asReadOnly
    private[protocol] final def readOnly: SingleRO[A] { type Needs = self.Needs } = SingleRO.of[A, self.Needs](self)

    // the same command, with the parameter at index set to value
    private[protocol] final def withParameter(index: Int, value: String): Single.Aux[A, self.Needs] =
      new Single[A] {
        override type Needs = self.Needs
        override val command: String                   = self.command
        override val parameters: Seq[Bulk]             = self.parameters.updated(index, Bulk(value))
        override def decodeRESP2(resp: RESP): Maybe[A] = self.decodeRESP2(resp)
        override def decodeRESP3(resp: RESP): Maybe[A] = self.decodeRESP3(resp)
      }

    // the same command, which can be sent across slots: each of its keys comes with width - 1 parameters after it, and its parts' replies
    // are joined as join says
    private[protocol] def splitting(width: Int, join: Single.Join): Single.Splittable[A] { type Needs = self.Needs } =
      Single.splittable[A, self.Needs](self, width, join)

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

    /** A command whose keys can be in different slots of a cluster: MGET, MSET, DEL, UNLINK, EXISTS or TOUCH. A client of a cluster doesn't
      * send it when they are, unless it's sent [[acrossSlots]]
      */
    sealed trait Splittable[+A] extends Single[A] { self =>
      // how many parameters each key takes up, itself first, and how the replies of the command's parts are joined
      private[protocol] def width: Int
      private[protocol] def join: Join

      /** The same command, which a client of a cluster sends in parts, one for each slot of its keys, each to the node that serves the
        * slot. Their replies are joined into the one the command would have had: MGET's values in the order of the keys, the counts of DEL,
        * UNLINK, EXISTS and TOUCH added up, and MSET's OK once every part replied OK. The parts don't run as one command: other clients can
        * see some of them done and not the others, and when one fails, the others may have run. A server that isn't a cluster gets the
        * command as it is.
        *
        * {{{
        * client.send(mget[Option[String], Option[String]]("a", "b").acrossSlots)
        * }}}
        */
      def acrossSlots: AcrossSlots[A] { type Needs = self.Needs } = Single.sentAcrossSlots[A, self.Needs](self, width, join)

      override def map[B, N >: Needs <: Needs](f: A => B): Splittable[B] { type Needs = N } =
        Single.splittable[B, N](super.map[B, N](f), width, join)
    }

    /** A command a client of a cluster sends in parts, one for each slot of its keys, as [[Splittable.acrossSlots]] makes */
    sealed trait AcrossSlots[+A] extends Splittable[A] { self =>

      // the parts, one for each slot of the keys, in the order the slots first come: the slot, the positions of its keys among all, and
      // the part, its reply read as it is
      private[laserdisc] final lazy val parts: Seq[(Int, Seq[Int], Single[RESP])] = {
        val keyed = parameters.grouped(width).toVector
        val slots = keyed.map(each => Routing.slot(each.head.bytes))
        slots.distinct.map { slot =>
          val at              = slots.indices.filter(slots(_) == slot)
          val keys: Seq[Bulk] = at.flatMap(keyed(_))
          (slot, at, Protocol(command, keys).as(using RESPRead.raw))
        }
      }

      // the command's reply, read from those of its parts, in their order
      private[laserdisc] final def joined(replies: Seq[RESP], version: RESPVersion): Maybe[A] = {
        def unexpected(reply: RESP): Maybe[RESP] = Left(RESPDecErr(s"Unexpected reply to a part of $command: ${RESPDecErr.shown(reply)}"))
        val whole                                = join match {
          case Join.InOrder =>
            parts
              .zip(replies)
              .foldLeft[Maybe[Vector[(Int, RESP)]]](Right(Vector.empty)) {
                case (Right(all), ((_, at, _), Arr(values))) if values.size == at.size => Right(all ++ at.zip(values))
                case (Right(_), (_, other))                                            => unexpected(other).map(_ => Vector.empty)
                case (failed, _)                                                       => failed
              }
              .map(all => Arr(all.sortBy(_._1).map(_._2).toList))
          case Join.Sum =>
            replies
              .foldLeft[Maybe[Long]](Right(0L)) {
                case (Right(sum), Num(n)) => Right(sum + n)
                case (Right(_), other)    => unexpected(other).map(_ => 0L)
                case (failed, _)          => failed
              }
              .map(Num(_))
          case Join.AllOK => replies.find(_ != Str("OK")).fold[Maybe[RESP]](Right(Str("OK")))(unexpected)
        }
        whole.flatMap(decode(_, version))
      }

      override def acrossSlots: AcrossSlots[A] { type Needs = self.Needs } = this

      override private[laserdisc] final def inParts: Option[AcrossSlots[A]] = Some(this)

      override def map[B, N >: Needs <: Needs](f: A => B): AcrossSlots[B] { type Needs = N } =
        Single.sentAcrossSlots[B, N](super.map[B, N](f), width, join)
    }

    // how the replies of a command's parts are joined: in the order of the keys, added up, or as OK when each is
    private[protocol] sealed trait Join
    private[protocol] object Join {
      case object InOrder extends Join
      case object Sum     extends Join
      case object AllOK   extends Join
    }

    private[protocol] final def splittable[A, N <: RESPVersion](
        single: Single.Aux[A, N],
        width0: Int,
        join0: Join
    ): Splittable[A] { type Needs = N } =
      new Splittable[A] {
        override type Needs = N
        override val command: String                   = single.command
        override val parameters: Seq[Bulk]             = single.parameters
        override def decodeRESP2(resp: RESP): Maybe[A] = single.decodeRESP2(resp)
        override def decodeRESP3(resp: RESP): Maybe[A] = single.decodeRESP3(resp)

        override private[protocol] val width: Int = width0
        override private[protocol] val join: Join = join0
      }

    private final def sentAcrossSlots[A, N <: RESPVersion](
        single: Single.Aux[A, N],
        width0: Int,
        join0: Join
    ): AcrossSlots[A] { type Needs = N } =
      new AcrossSlots[A] {
        override type Needs = N
        override val command: String                   = single.command
        override val parameters: Seq[Bulk]             = single.parameters
        override def decodeRESP2(resp: RESP): Maybe[A] = single.decodeRESP2(resp)
        override def decodeRESP3(resp: RESP): Maybe[A] = single.decodeRESP3(resp)

        override private[protocol] val width: Int = width0
        override private[protocol] val join: Join = join0
      }
  }

  /** A single command that reads keys and doesn't change them, as the server flags `readonly` in COMMAND INFO: only such a command can be
    * sent `cached` or `notCached`, as the server tracks the keys of reads alone. The version imports' reads are, and `asReadOnly` makes one
    * of your own
    */
  sealed trait SingleRO[+A] extends Single[A] { self =>
    override def map[B, N >: Needs <: Needs](f: A => B): SingleRO[B] { type Needs = N } = SingleRO.of[B, N](super.map[B, N](f))

    override private[protocol] def splitting(width: Int, join: Single.Join): SingleRO.Splittable[A] { type Needs = self.Needs } =
      SingleRO.splittable[A, self.Needs](self, width, join)
  }

  object SingleRO {

    /** A read-only command that works under either protocol, RESP2 or RESP3, as `asReadOnly` makes */
    final type Both[+A] = SingleRO[A] { type Needs = RESPVersion }

    /** A read-only command that only works under RESP3, as `asReadOnlyRESP3` makes */
    final type RESP3[+A] = SingleRO[A] { type Needs = RESPVersion.RESP3 }

    /** As [[Single.WhenRESP3]], keeping the command read-only */
    implicit final class WhenRESP3[A](private val single: SingleRO.Both[A]) {

      /** The same command, its reply read from the RESP3 reply kind `B` when the client speaks RESP3 */
      def whenRESP3[B](implicit R: RESPRead.Aux[B, A]): SingleRO.Both[A] =
        SingleRO.of[A, RESPVersion](Single.WhenRESP3(single).whenRESP3[B])
    }

    /** A read-only command whose keys can be in different slots of a cluster, as MGET and EXISTS: sent [[acrossSlots]], it stays so */
    sealed trait Splittable[+A] extends Single.Splittable[A] with SingleRO[A] { self =>
      override def acrossSlots: SingleRO.AcrossSlots[A] { type Needs = self.Needs } =
        SingleRO.sentAcrossSlots[A, self.Needs](self, width, join)

      override def map[B, N >: Needs <: Needs](f: A => B): SingleRO.Splittable[B] { type Needs = N } =
        SingleRO.splittable[B, N](super.map[B, N](f), width, join)
    }

    /** A read-only command sent across slots, as [[Splittable.acrossSlots]] makes */
    sealed trait AcrossSlots[+A] extends Single.AcrossSlots[A] with SingleRO.Splittable[A] { self =>
      override final def acrossSlots: SingleRO.AcrossSlots[A] { type Needs = self.Needs } = this

      override final def map[B, N >: Needs <: Needs](f: A => B): SingleRO.AcrossSlots[B] { type Needs = N } =
        SingleRO.sentAcrossSlots[B, N](super.map[B, N](f), width, join)
    }

    // the command, read-only, needing N
    private[protocol] final def of[A, N <: RESPVersion](single: Single[A]): SingleRO[A] { type Needs = N } =
      new SingleRO[A] {
        override type Needs = N
        override val command: String                   = single.command
        override val parameters: Seq[Bulk]             = single.parameters
        override def decodeRESP2(resp: RESP): Maybe[A] = single.decodeRESP2(resp)
        override def decodeRESP3(resp: RESP): Maybe[A] = single.decodeRESP3(resp)
      }

    private final def splittable[A, N <: RESPVersion](
        single: Single[A],
        width0: Int,
        join0: Single.Join
    ): SingleRO.Splittable[A] { type Needs = N } =
      new SingleRO.Splittable[A] {
        override type Needs = N
        override val command: String                   = single.command
        override val parameters: Seq[Bulk]             = single.parameters
        override def decodeRESP2(resp: RESP): Maybe[A] = single.decodeRESP2(resp)
        override def decodeRESP3(resp: RESP): Maybe[A] = single.decodeRESP3(resp)

        override private[protocol] val width: Int        = width0
        override private[protocol] val join: Single.Join = join0
      }

    private final def sentAcrossSlots[A, N <: RESPVersion](
        single: Single[A],
        width0: Int,
        join0: Single.Join
    ): SingleRO.AcrossSlots[A] { type Needs = N } =
      new SingleRO.AcrossSlots[A] {
        override type Needs = N
        override val command: String                   = single.command
        override val parameters: Seq[Bulk]             = single.parameters
        override def decodeRESP2(resp: RESP): Maybe[A] = single.decodeRESP2(resp)
        override def decodeRESP3(resp: RESP): Maybe[A] = single.decodeRESP3(resp)

        override private[protocol] val width: Int        = width0
        override private[protocol] val join: Single.Join = join0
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

  /** A read whose keys are tracked, or not, as `on` says: CLIENT CACHING YES or NO, then the read, which the caching applies to, as
    * `cached` and `notCached` make. They go together, so nothing comes in between, and the command's result is its own: it fails with the
    * server's refusal of CLIENT CACHING, when it's refused
    */
  sealed trait Cached[+A] extends Protocol[A] { self =>
    private[laserdisc] val on: Boolean
    private[laserdisc] val command: Single[A]

    // the CLIENT CACHING sent before the command
    private[laserdisc] final def caching: Single[OK] =
      Protocol("CLIENT", "CACHING" :: (if (on) "YES" else "NO") :: Nil).as[Str, OK]

    // its parts, when its command is sent across slots, each sent with the same CLIENT CACHING, as it applies only to the command after it
    override private[laserdisc] final def inParts: Option[Single.AcrossSlots[A]]     = command.inParts
    override private[laserdisc] final def asPart(part: Single[RESP]): Protocol[RESP] = Protocol.cachedNeeding[RESP, Needs](on, part)

    // both in a transaction, as after an ASK, where ASKING lets in only the command after it
    override private[laserdisc] final def cachedInTransaction: Option[Multi[A]] = command.inTransactionAfter(caching)

    override private[laserdisc] final def frames: Seq[RESP] = Seq(caching.encode, command.encode)

    override private[laserdisc] final def decodeReplies(replies: Seq[RESP], version: RESPVersion): Maybe[A] =
      caching.decode(replies.head, version).flatMap(_ => command.decode(replies(1), version))

    override final def map[B, N >: Needs <: Needs](f: A => B): Cached[B] { type Needs = N } =
      Protocol.cachedNeeding[B, N](on, command.map[B, command.Needs](f))

    override final def toString: String = s"Protocol(CLIENT CACHING ${if (on) "YES" else "NO"} ${command.command})"
  }

  // the command, cached as `on` says, needing N: what the command needs, or RESP3, where CLIENT CACHING does
  private[laserdisc] final def cachedNeeding[A, N <: RESPVersion](on0: Boolean, command0: Single[A]): Cached[A] { type Needs = N } =
    new Cached[A] {
      override type Needs = N
      override private[laserdisc] val on: Boolean        = on0
      override private[laserdisc] val command: Single[A] = command0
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

    /** As `as`, for a command that reads keys and doesn't change them, which can then be sent `cached` or `notCached`
      *
      * {{{
      * Protocol("JSON.GET", key).asReadOnly[Bulk, String].cached
      * }}}
      */
    final def asReadOnly[A, B](implicit R: RESPRead.Aux[A, B]): SingleRO.Both[B] = SingleRO.of[B, RESPVersion](as[A, B])

    /** As `asRESP3`, for a command that reads keys and doesn't change them */
    final def asReadOnlyRESP3[A, B](implicit R: RESPRead.Aux[A, B]): SingleRO.RESP3[B] = SingleRO.of[B, RESPVersion.RESP3](asRESP3[A, B])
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
  final def multi[In <: NonEmptyTuple, Out <: Tuple](in: In)(
      implicit M: MultiResults.Aux[In, Out],
      needs: TransactionNeeds[In]
  ): Multi[Option[Out]] { type Needs = needs.Needs } =
    new Multi[Option[Out]] {
      override type Needs = needs.Needs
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
