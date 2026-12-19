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

import com.comcast.ip4s.SocketAddress

import scala.concurrent.duration.FiniteDuration

// why an error happened: its message, or the first of its causes' when it has none, as fs2's TLS errors on Node.js, or else what it is
private object Reason {
  def of(error: Throwable): String =
    Iterator.iterate(error)(_.getCause).takeWhile(_ != null).take(16).map(_.getMessage).find(_ != null).getOrElse(error.getClass.getName)
}

/** The connection closed, or failed, before the reply came: `cause` is the socket's error when there was one, such as a reset */
final case class ServerTerminatedConnection(redisAddress: RedisAddress, cause: Option[Throwable] = None)
    extends RuntimeException(
      s"Server $redisAddress terminated client connection${cause.fold("")(c => s": ${Reason.of(c)}")}",
      cause.orNull,
      true,
      false
    )

/** What the server sent couldn't be read: a line that doesn't end, or something that isn't RESP. The client closed the connection, and
  * `reason` says what was wrong
  */
final case class UnreadableReply(redisAddress: RedisAddress, reason: String)
    extends RuntimeException(s"A reply from $redisAddress couldn't be read, so the connection was closed: $reason", null, true, false)

/** A reply was bigger than `limit` bytes, the `maxReplySize` of the client or subscriber, so the connection was closed */
final case class ReplyTooBig(redisAddress: RedisAddress, limit: Int)
    extends RuntimeException(s"A reply from $redisAddress was bigger than $limit bytes, so the connection was closed", null, true, false)

/** The server stopped replying, so the connection was closed: for a [[RedisClient]], a reply was late by more than its send's timeout; for
  * a [[RedisSubscriber]], the server didn't confirm the subscription within 30 seconds, or said nothing for a whole round of its pings
  */
final case class ServerNotResponding(redisAddress: RedisAddress)
    extends RuntimeException(s"Server $redisAddress stopped replying", null, true, false)

/** Connecting to `address` took longer than `after`, the connect timeout */
final case class ConnectTimedOut(address: SocketAddress[com.comcast.ip4s.Host], after: FiniteDuration)
    extends RuntimeException(s"Connecting to $address timed out after $after", null, true, false)

/** The keys of a transaction were watched on a connection that's gone, and the server dropped the watch with it, so none of the
  * transaction's commands were sent: watch the keys again, read their values again and send the transaction again
  */
final case class WatchLost(redisAddress: RedisAddress)
    extends RuntimeException(
      s"The connection to $redisAddress that the keys were watched on was closed, and the server dropped the watch with it, so none of the transaction's commands were sent",
      null,
      true,
      false
    )

/** A transaction typed as plain commands, as at the CLI, was on a connection that's gone, or lost the watch it needed, and the server
  * dropped it: what's sent until EXEC or DISCARD ends it isn't sent, so that nothing runs outside it
  */
final case class TransactionLost(redisAddress: RedisAddress)
    extends RuntimeException(
      s"The transaction begun with MULTI on the connection to $redisAddress is gone, with that connection or with the watch it needed, so this wasn't sent: EXEC or DISCARD ends it",
      null,
      true,
      false
    )

/** As [[WatchLost]], and the server also refused `command`, DISCARD or UNWATCH, which ends the watch on the new connection, with `reply`,
  * so the client closed that connection too. None of the transaction's commands ran
  */
final case class WatchCleanupRefused(redisAddress: RedisAddress, command: String, reply: String)
    extends RuntimeException(
      s"Server $redisAddress didn't say OK to the $command ending a transaction whose watch was lost, so the connection was closed. It said: ${protocol.RESPDecErr
          .capped(reply)}",
      null,
      true,
      false
    )

/** The server refused to log in or to select the database, with `reason`: the client stops, unless it refused only for now */
final case class ConnectionSetupRefused(redisAddress: RedisAddress, reason: Throwable)
    extends RuntimeException(s"Server $redisAddress refused to set up the connection: ${Reason.of(reason)}", reason, true, false)

/** `command`, such as SUBSCRIBE or MONITOR, starts a feed of messages, which a client's connection can't carry, so it wasn't sent: open a
  * [[RedisSubscriber]] for it
  */
final case class FeedCommandRefused(command: String)
    extends RuntimeException(s"$command isn't sent on a client: use RedisSubscriber", null, true, false)

/** CLIENT CACHING applies to the next command on its connection, which can be another send's, so it wasn't sent alone: send the command
  * it's for `cached` or `notCached`, which send both together
  */
object CachingCommandRefused
    extends RuntimeException(
      "CLIENT CACHING isn't sent alone, as it applies to the next command on the connection: send that command cached or notCached",
      null,
      true,
      false
    )

/** `command`, such as WATCH, MULTI or SUBSCRIBE, was sent `cached` or `notCached`: the client looks out for it only when it's sent as it
  * is, and caching only applies to commands that read keys, so it wasn't sent
  */
final case class CachedCommandRefused(command: String)
    extends RuntimeException(
      s"$command isn't sent cached: send it as it is, as caching only applies to commands that read keys",
      null,
      true,
      false
    )

/** No server could be reached, or each closed the connection before answering: `cause` is why the last attempt failed */
final case class ServerUnavailable(cause: Throwable)
    extends RuntimeException(s"No server available: ${Reason.of(cause)}", cause, true, false)

/** The keys of `command` are in different slots of the cluster, `slots`, so it wasn't sent: a cluster runs a command only when its keys are
  * in one slot, as keys with the same tag are, like `{user1}:name` and `{user1}:email`. MGET, MSET, DEL, UNLINK, EXISTS and TOUCH can also
  * be sent `acrossSlots`, in parts, one for each slot
  */
final case class CrossSlotRefused(command: String, slots: Seq[Int])
    extends RuntimeException(
      s"$command wasn't sent, as its keys are in different slots of the cluster, ${slots.mkString(", ")}: give them the same {tag}" +
        (if (CrossSlotRefused.Splittable(command)) ", or send it in parts with acrossSlots" else ""),
      null,
      true,
      false
    )

object CrossSlotRefused {
  // the commands that can be sent across slots
  private final val Splittable: Set[String] = Set("MGET", "MSET", "DEL", "UNLINK", "EXISTS", "TOUCH")
}

/** `command`, sent `acrossSlots`, failed for its keys in `slot`, as `cause` says, while its parts for the other slots may have run */
final case class AcrossSlotsFailed(command: String, slot: Int, cause: Throwable)
    extends RuntimeException(
      s"$command, sent across slots, failed for its keys in slot $slot, and its parts for the other slots may have run: ${Reason.of(cause)}",
      cause,
      true,
      false
    )

/** `command`, as DBSIZE or SCRIPT LOAD, is meant for every node of the cluster, as the server says, so it wasn't sent to one: send it to
  * each of `client.primaries` with `client.node(address)`
  */
final case class EveryNodeCommandRefused(command: String)
    extends RuntimeException(
      s"$command is meant for every node of the cluster, so it wasn't sent to one: send it to each of client.primaries with client.node",
      null,
      true,
      false
    )

/** `command` wasn't sent, as the client couldn't find out where it goes in the cluster: COMMAND INFO, which says where a command's keys are
  * and whether it's meant for every node, failed with `reason`, as for a user an ACL rule doesn't let run it. The next send asks again
  */
final case class CommandInfoUnavailable(command: String, reason: String)
    extends RuntimeException(
      s"$command wasn't sent, as the client couldn't find out where it goes in the cluster: COMMAND INFO failed with " +
        protocol.RESPDecErr.capped(reason),
      null,
      true,
      false
    )

/** Tracking wasn't turned on again on the new connection to `redisAddress`, for `reason`, so what's read isn't tracked any more: the server
  * refused, as when an ACL rule no longer lets the user run CLIENT TRACKING, or the notices went to another connection, whose id may be
  * another's by then. For the first, each stream of `invalidations` gets `Everything`, then fails with this, and so does one started until
  * `client.tracking` is sent again and the server agrees. For the second, `trackingStops` gives it
  */
final case class TrackingRefused(redisAddress: RedisAddress, reason: String)
    extends RuntimeException(
      s"Tracking wasn't turned on again on the new connection to $redisAddress, so what's read isn't tracked: ${protocol.RESPDecErr.capped(reason)}",
      null,
      true,
      false
    )

/** A subscriber opened with `resubscribing` lost its subscription's connection, with `cause`, and subscribes again, giving this in its
  * stream in place of the messages published until it has: they're lost
  */
final case class SubscriptionInterrupted(cause: Throwable)
    extends RuntimeException(
      s"The subscription's connection was lost, so messages published until it's back are lost: ${Reason.of(cause)}",
      cause,
      true,
      false
    )

/** The subscription to the shard channel `channel` ended, as the cluster moved the channel's slot to another node: messages published since
  * may be lost. Opening the subscription again follows the cluster to that node, and a subscriber opened with `resubscribing` does it on
  * its own, giving this in its stream in place of what may have been lost
  */
final case class ShardChannelMoved(channel: String)
    extends RuntimeException(s"The subscription to $channel ended, as the cluster moved its slot to another node", null, true, false)

/** The client was opened with `ClusterMode.Cluster()`, and the server refused CLUSTER SLOTS, as one that doesn't run as a cluster does,
  * with `reason`
  */
final case class NotACluster(reason: String)
    extends RuntimeException(s"The server doesn't run as a cluster: ${protocol.RESPDecErr.capped(reason)}", null, true, false)

/** The client was closed: what's sent to it after, or was waiting for its reply, fails with this */
object ClientTerminated extends RuntimeException("Client terminated connection", null, true, false)

/** The server sent `resp` with no command waiting for a reply, which closes the connection, as its replies would be out of step */
final case class NoInFlightRequest(resp: RESP)
    extends RuntimeException(protocol.RESPDecErr.capped(s"Got unsolicited message from server: $resp"), null, true, false)

/** `host` and `port` don't make an address that can be connected to */
final case class InvalidSocketAddress(host: Host, port: Port)
    extends RuntimeException(s"SocketAddress creation failed. Invalid Host or Port: ${host.value}, ${port.value}", null, true, false)

/** A send's replies didn't all come within its timeout: `protocol` is the first command still without a reply, which may have run */
final case class RequestTimedOut[A](protocol: Protocol[A]) extends RuntimeException(s"The request $protocol timed-out", null, true, false)
