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

import laserdisc.fs2.literals.*
import laserdisc.protocol.Features

import java.lang.reflect.{Method, Modifier}

final class RedisReadsSpec     extends ReadsSpec(LiveServers.port(6379), "redis", LiveServers.redis)
final class ValkeyReadsSpec    extends ReadsSpec(LiveServers.port(6381), "valkey", LiveServers.valkey)
final class DragonflyReadsSpec extends ReadsSpec(LiveServers.port(6382), "dragonfly", laserdisc.dragonfly_2_0)

// the read-only commands of an import, which `cached` and `notCached` take, are those the server flags readonly and that have keys
abstract class ReadsSpec(p: Port, server: String, version: Features) extends LaserdiscFs2Suite(p) {

  // a command's name, as a method is named: without spaces or underscores, OBJECT ENCODING as objectencoding
  private def named(command: String): String = command.toLowerCase.filter(c => c != ' ' && c != '_' && c != '|')

  // the methods named otherwise than their command
  private val commandOf: Map[String, String] = Map(
    "objencoding"     -> "objectencoding",
    "objfreq"         -> "objectfreq",
    "objidletime"     -> "objectidletime",
    "objrefcount"     -> "objectrefcount",
    "typeof"          -> "type",
    "lcsidx"          -> "lcs",
    "lcslen"          -> "lcs",
    "stralgolcs"      -> "stralgo",
    "stralgolcslen"   -> "stralgo",
    "stralgolcsidx"   -> "stralgo",
    "xinfostreamfull" -> "xinfostream",
    "rogeoradius"     -> "georadiusro",
    "evalroargs"      -> "evalro",
    "evalsharoargs"   -> "evalsharo",
    "fcallroargs"     -> "fcallro"
  )

  // the commands built by the same methods as another: `ro.georadius` builds GEORADIUSBYMEMBER_RO for a member
  private val builtBy: Map[String, String] = Map("georadiusbymemberro" -> "georadiusro")

  // the server's commands flagged readonly that have keys, subcommands as OBJECT ENCODING, by name, and those it flags readonly without
  // listing their subcommands, as Redis 6.2 does OBJECT and XINFO, and Dragonfly MEMORY and XINFO
  private lazy val (serverReads: Set[String], readGroups: Set[String]) = {
    def strings(resp: RESP): List[String] = resp match {
      case Arr(all)  => all.collect { case Str(s) => s; case Bulk(s) => s }
      case Uniq(all) => all.collect { case Str(s) => s; case Bulk(s) => s }
      case _         => Nil
    }
    def readonly(flags: RESP): Boolean   = strings(flags).contains("readonly")
    def reads(entry: RESP): List[String] = entry match {
      case Arr(name :: _ :: flags :: Num(first) :: rest) =>
        val own         = strings(Arr(name :: Nil)).filter(_ => readonly(flags) && (first != 0L || strings(flags).contains("movablekeys")))
        val subcommands = rest.drop(5).headOption.collect { case Arr(all) => all.flatMap(reads) }.getOrElse(Nil)
        own.map(named) ++ subcommands
      case _ => Nil
    }
    def groups(entry: RESP): List[String] = entry match {
      case Arr(name :: _ :: flags :: _ :: rest) if readonly(flags) && rest.drop(5).isEmpty => strings(Arr(name :: Nil)).map(named)
      case _                                                                               => Nil
    }
    client.send(Protocol("COMMAND", EmptyTuple).as(using protocol.RESPRead.raw)).unsafeRunSync()(using runtime) match {
      case Right(Arr(all)) => (all.flatMap(reads).toSet, all.flatMap(groups).toSet)
      case other           => fail(s"$server replied to COMMAND with $other")
    }
  }

  // a read, as the server flags it, or a subcommand of one it flags without listing them
  private def readByServer(name: String): Boolean =
    serverReads(name) || (subcommands(name) && readGroups.exists(group => name.startsWith(group) && name != group))

  // the commands of the import, by name, and those of them that are subcommands, as OBJECT ENCODING
  private val supported: Set[String]   = version.supported.map(s => named(s.takeWhile(_ != ':'))).toSet
  private val subcommands: Set[String] = version.supported.map(_.takeWhile(_ != ':')).filter(_.contains(' ')).map(named).toSet

  private def commands(m: Method): Boolean = classOf[Protocol.Single[?]].isAssignableFrom(m.getReturnType)
  private def isRead(m: Method): Boolean   = classOf[Protocol.SingleRO[?]].isAssignableFrom(m.getReturnType)

  // the import's commands, by the name of the command each builds, with whether each overload is a read: those of a group as OBJECT under
  // its name
  private lazy val methods: Map[String, List[Boolean]] = {
    def publicOf(o: AnyRef): List[Method] =
      o.getClass.getMethods.toList.filter(m => Modifier.isPublic(m.getModifiers) && m.getDeclaringClass != classOf[Object])
    val top    = publicOf(version)
    val groups = top.filter { m =>
      m.getParameterCount == 0 && !commands(m) && m.getReturnType.getName.startsWith("laserdisc.protocol.") &&
      !m.getReturnType.getName.contains("Forever")
    }
    val grouped = groups.flatMap { g =>
      val group = g.invoke(version)
      // a group of subcommands, as OBJECT, or of commands also found under their own name, as `hyperloglog`
      def inGroup(m: Method): String = {
        val joined = named(g.getName) + named(m.getName)
        Some(commandOf.getOrElse(joined, joined)).filter(supported).getOrElse(named(m.getName))
      }
      if (group == null) Nil else publicOf(group).filter(commands).map(m => inGroup(m) -> isRead(m))
    }
    val all = top.filter(commands).map(m => named(m.getName) -> isRead(m)) ++ grouped
    all.groupBy { case (name, _) => commandOf.getOrElse(name, name) }.map { case (name, each) => name -> each.map(_._2) }
  }

  test(s"each read of the import a $server client has is one the server flags readonly, and each of the server's reads is tagged") {
    val notReads = methods.collect { case (name, each) if each.contains(true) && !readByServer(name) => name }.toList.sorted
    assertEquals(notReads, Nil, "tagged as reads, but the server doesn't flag them readonly")

    val untagged = methods
      .collect {
        case (name, each) if serverReads(name) && each.contains(false) => name
      }
      .toList
      .sorted
    assertEquals(untagged, Nil, "reads the server flags readonly, not tagged")

    val missing = (serverReads & supported).filterNot(name => methods.contains(builtBy.getOrElse(name, name))).toList.sorted
    assertEquals(missing, Nil, "reads the import has, not found among its methods")
  }
}
