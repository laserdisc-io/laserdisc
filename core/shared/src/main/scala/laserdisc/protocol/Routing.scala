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

import scodec.bits.ByteVector

import ServerInspection.{BeginSearch, CommandInfo6_2, CommandInfo7_0, FindKeys, KeySpecification}

/** Where a command goes in a cluster: the slot of a key, and the keys of a command, as its COMMAND INFO says where they are */
private[laserdisc] object Routing {
  final val Slots = 16384

  /** The slot of a key: the CRC16 of its bytes, or of those between its first `{` and the first `}` after it when there are some */
  final def slot(key: ByteVector): Int = {
    val open  = key.indexOfSlice(OpenBrace)
    val close = if (open < 0) -1L else key.drop(open + 1).indexOfSlice(CloseBrace)
    val tag   = if (close > 0) key.slice(open + 1, open + 1 + close) else key
    crc16(tag) & (Slots - 1)
  }

  /** What a command's keys are, from what COMMAND INFO says of it and of its subcommands */
  sealed trait Keys
  object Keys {

    /** The command takes no key, or none in this use of it, as EVAL with no key: any node can run it */
    case object Empty extends Keys

    /** Every key of the command */
    final case class All(keys: List[Bulk]) extends Keys

    /** Some of the command's keys, the first one first, as where the others are isn't sure: the server checks them */
    final case class First(key: Bulk) extends Keys

    /** Only the server can tell, with COMMAND GETKEYS */
    case object AskServer extends Keys
  }

  /** What finds a command's keys in the words it's sent as, its name first */
  final type Finder = IndexedSeq[Bulk] => Keys

  /** What the client knows of a command from COMMAND INFO, given the words it's sent as, its name first: where its keys are, and, when it's
    * meant for every node of a cluster, its name, as SCRIPT LOAD, as the server says with a request policy, which only Redis 7 and Valkey
    * say
    */
  final case class Command(keys: Finder, everyNode: IndexedSeq[Bulk] => Option[String])

  // meant for every node, as the servers say, but meaningful on one, or set on each connection by the client
  private val OnOneNode = Set("ping", "info", "client|setname", "client|setinfo")

  // the request policies of commands meant for every primary, or every node
  private val EveryNode = Set("request_policy:all_shards", "request_policy:all_nodes")

  private def everyNode(info: CommandInfo7_0, words: IndexedSeq[Bulk]): Option[String] = {
    val command = subcommand(info, words)
    val meant   = !OnOneNode(Ascii.lower(command.name)) && command.tips.exists(tip => EveryNode(Ascii.lower(tip)))
    if (meant) Some(Ascii.upper(command.name).replace('|', ' ')) else None
  }

  /** What COMMAND INFO says of each command asked about, read as each server sends it: with key specifications and request policies, as
    * Redis 7 and Valkey, then with first and last keys, as KeyDB, then as Dragonfly, whose first and last keys can be wrong. `None` for a
    * command the server doesn't have
    */
  final def commands(reply: RESP, speaking: RESPVersion): Maybe[Seq[Option[Command]]] = {
    def as[S, I](read: Read[S, Seq[Option[I]]])(command: I => Command)(implicit S: RESPSub[S]): () => Maybe[Seq[Option[Command]]] =
      () => RESPRead.instance(read).read(reply).map(_.map(_.map(command)))
    def withSpecifications(info: CommandInfo7_0)            = Command(keys(info, _), everyNode(info, _))
    def byPositions(trusted: Boolean)(info: CommandInfo6_2) = Command(keys(info, _, trusted), _ => None)
    val attempts                                            = speaking match {
      case _: RESPVersion.RESP2 =>
        List(
          as(ServerInspection.commandInfos7_0)(withSpecifications),
          as(ServerInspection.commandInfos6_2)(byPositions(trusted = true)),
          as(ServerInspection.commandInfosDragonfly)(byPositions(trusted = false))
        )
      case _: RESPVersion.RESP3 =>
        List(
          as(ServerInspection.commandInfos7_0RESP3)(withSpecifications),
          as(ServerInspection.commandInfos6_2RESP3)(byPositions(trusted = true)),
          as(ServerInspection.commandInfosDragonflyRESP3)(byPositions(trusted = false))
        )
    }
    // the first reader that reads it, or the first one's error when none does
    val first = attempts.head()
    attempts.tail.foldLeft(first)((found, next) => if (found.isRight) found else next().fold(_ => found, Right(_)))
  }

  /** The keys of a command sent as `words`, its name first, by the key specifications of a server that has them, as Redis 7 and Valkey */
  final def keys(info: CommandInfo7_0, words: IndexedSeq[Bulk]): Keys = {
    val command = subcommand(info, words)
    if (command.keySpecifications.isEmpty) byPositions(command, words, trusted = true)
    else {
      val found    = command.keySpecifications.map(bySpecification(_, words))
      val complete =
        command.keySpecifications.forall(spec => !spec.flags.exists(_.equalsIgnoreCase("incomplete"))) && found.forall(_.nonEmpty)
      found.flatMap(_.getOrElse(Nil)).toList match {
        case Nil if complete => Keys.Empty
        case Nil             => Keys.AskServer
        case all if complete => Keys.All(all)
        case first :: _      => Keys.First(first)
      }
    }
  }

  /** The keys of a command sent as `words`, its name first, by the first key, last key and step a server says, as Redis 6 and KeyDB, which
    * say which commands' keys move, then trusted, and Dragonfly, which doesn't, then only the first key found is used
    */
  final def keys(info: CommandInfo6_2, words: IndexedSeq[Bulk], trusted: Boolean): Keys = byPositions(info, words, trusted)

  private def byPositions(info: CommandInfo6_2, words: IndexedSeq[Bulk], trusted: Boolean): Keys =
    if (info.flags.exists(_.equalsIgnoreCase("movablekeys"))) Keys.AskServer
    else if (info.firstKey <= 0) Keys.Empty
    else {
      val last = if (info.lastKey < 0) words.size + info.lastKey else info.lastKey
      stepping(info.firstKey, last, info.step, words) match {
        case Nil            => Keys.Empty
        case all if trusted => Keys.All(all)
        case first :: _     => Keys.First(first)
      }
    }

  // the subcommand's information when the command has subcommands and the second word names one, as OBJECT ENCODING
  private def subcommand(info: CommandInfo7_0, words: IndexedSeq[Bulk]): CommandInfo7_0 =
    if (words.size < 2) info
    else {
      val name = s"${info.name}|${words(1).value}"
      info.subcommands.find(_.name.equalsIgnoreCase(name)).getOrElse(info)
    }

  // as Redis finds keys by a specification: None when it can't, and the keys it finds otherwise, none if the words are too few or a count
  // of keys isn't a number, so the server replies with what's wrong
  private def bySpecification(spec: KeySpecification, words: IndexedSeq[Bulk]): Option[List[Bulk]] = {
    val begin = spec.beginSearch match {
      case BeginSearch.Index(position)             => Some(Some(position))
      case BeginSearch.Keyword(keyword, startFrom) => Some(afterKeyword(keyword, startFrom, words))
      case BeginSearch.Unknown                     => None
    }
    begin.flatMap {
      case None        => Some(Nil)
      case Some(first) =>
        spec.findKeys match {
          case FindKeys.Range(lastKey, keyStep, limit) =>
            val last =
              if (lastKey >= 0) first + lastKey
              else if (limit <= 1) words.size + lastKey
              else first + (words.size - first) / limit + lastKey
            Some(stepping(first, last, keyStep, words))
          case FindKeys.KeyNum(keyCountIndex, firstKey, keyStep) =>
            val keyCount = words.lift(first + keyCountIndex).flatMap(word => count(word.value))
            Some(keyCount.fold(List.empty[Bulk])(n => stepping(first + firstKey, first + firstKey + n - 1, keyStep, words)))
          case FindKeys.Unknown => None
        }
    }
  }

  // the position after the keyword, looked for from startFrom onwards, or backwards from the end when it's negative, never at the name
  private def afterKeyword(keyword: String, startFrom: Int, words: IndexedSeq[Bulk]): Option[Int] = {
    val positions =
      if (startFrom > 0) startFrom until words.size - 1
      else words.size + startFrom until 0 by -1
    positions.find(i => i >= 1 && words(i).value.equalsIgnoreCase(keyword)).map(_ + 1)
  }

  // a count of keys as Redis reads it: digits only, and few enough for an Int
  private def count(s: String): Option[Int] =
    if (s.nonEmpty && s.length <= 9 && s.forall(c => c >= '0' && c <= '9')) Some(s.toInt) else None

  private def stepping(first: Int, last: Int, step: Int, words: IndexedSeq[Bulk]): List[Bulk] =
    if (step <= 0 || first < 1) Nil
    else (first to last by step).takeWhile(_ < words.size).map(words).toList

  private val OpenBrace  = ByteVector('{'.toByte)
  private val CloseBrace = ByteVector('}'.toByte)

  // CRC16-CCITT (XMODEM), as Redis Cluster's
  private val Table: Array[Int] = Array.tabulate(256) { byte =>
    (0 until 8).foldLeft(byte << 8) { (crc, _) =>
      if ((crc & 0x8000) != 0) ((crc << 1) ^ 0x1021) & 0xffff else (crc << 1) & 0xffff
    }
  }
  private def crc16(bytes: ByteVector): Int =
    bytes.foldLeft(0) { (crc, byte) =>
      ((crc << 8) ^ Table(((crc >> 8) ^ byte) & 0xff)) & 0xffff
    }
}
