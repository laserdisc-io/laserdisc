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

/** What a version's import, like `import laserdisc.redis_8_10.*`, gives from laserdisc's fs2 module, as `import laserdisc.fs2.*` does:
  * clients, subscribers, what they're opened with and what they fail with
  */
trait ClientExports extends ClientInstances {
  // where clients and subscribers are opened, and what they're opened with
  final type Credentials           = laserdisc.fs2.Credentials
  final type ClusterMode           = laserdisc.fs2.ClusterMode
  final type ReadFrom              = laserdisc.fs2.ReadFrom
  final type Reconnect             = laserdisc.fs2.Reconnect
  final type PosDuration           = laserdisc.fs2.PosDuration
  final type RedisAddress          = laserdisc.fs2.RedisAddress
  final type Tls[F[_]]             = laserdisc.fs2.Tls[F]
  final type DedicatedClient[F[_]] = laserdisc.fs2.DedicatedClient[F]
  final val RedisClient: laserdisc.fs2.RedisClient.type         = laserdisc.fs2.RedisClient
  final val RedisSubscriber: laserdisc.fs2.RedisSubscriber.type = laserdisc.fs2.RedisSubscriber
  final val Credentials: laserdisc.fs2.Credentials.type         = laserdisc.fs2.Credentials
  final val ClusterMode: laserdisc.fs2.ClusterMode.type         = laserdisc.fs2.ClusterMode
  final val ReadFrom: laserdisc.fs2.ReadFrom.type               = laserdisc.fs2.ReadFrom
  final val Reconnect: laserdisc.fs2.Reconnect.type             = laserdisc.fs2.Reconnect
  final val PosDuration: laserdisc.fs2.PosDuration.type         = laserdisc.fs2.PosDuration
  final val RedisAddress: laserdisc.fs2.RedisAddress.type       = laserdisc.fs2.RedisAddress
  final val Tls: laserdisc.fs2.Tls.type                         = laserdisc.fs2.Tls

  // what sends, clients and subscribers fail with
  final type ServerTerminatedConnection = laserdisc.fs2.ServerTerminatedConnection
  final type UnreadableReply            = laserdisc.fs2.UnreadableReply
  final type ReplyTooBig                = laserdisc.fs2.ReplyTooBig
  final type ServerNotResponding        = laserdisc.fs2.ServerNotResponding
  final type ConnectTimedOut            = laserdisc.fs2.ConnectTimedOut
  final type WatchLost                  = laserdisc.fs2.WatchLost
  final type TransactionLost            = laserdisc.fs2.TransactionLost
  final type WatchCleanupRefused        = laserdisc.fs2.WatchCleanupRefused
  final type ConnectionSetupRefused     = laserdisc.fs2.ConnectionSetupRefused
  final type FeedCommandRefused         = laserdisc.fs2.FeedCommandRefused
  final type CachedCommandRefused       = laserdisc.fs2.CachedCommandRefused
  final type ServerUnavailable          = laserdisc.fs2.ServerUnavailable
  final type CrossSlotRefused           = laserdisc.fs2.CrossSlotRefused
  final type AcrossSlotsFailed          = laserdisc.fs2.AcrossSlotsFailed
  final type EveryNodeCommandRefused    = laserdisc.fs2.EveryNodeCommandRefused
  final type CommandInfoUnavailable     = laserdisc.fs2.CommandInfoUnavailable
  final type TrackingRefused            = laserdisc.fs2.TrackingRefused
  final type SubscriptionInterrupted    = laserdisc.fs2.SubscriptionInterrupted
  final type ShardChannelMoved          = laserdisc.fs2.ShardChannelMoved
  final type NotACluster                = laserdisc.fs2.NotACluster
  final type NoInFlightRequest          = laserdisc.fs2.NoInFlightRequest
  final type InvalidSocketAddress       = laserdisc.fs2.InvalidSocketAddress
  final type RequestTimedOut[A]         = laserdisc.fs2.RequestTimedOut[A]
  final val ServerTerminatedConnection: laserdisc.fs2.ServerTerminatedConnection.type = laserdisc.fs2.ServerTerminatedConnection
  final val UnreadableReply: laserdisc.fs2.UnreadableReply.type                       = laserdisc.fs2.UnreadableReply
  final val ReplyTooBig: laserdisc.fs2.ReplyTooBig.type                               = laserdisc.fs2.ReplyTooBig
  final val ServerNotResponding: laserdisc.fs2.ServerNotResponding.type               = laserdisc.fs2.ServerNotResponding
  final val ConnectTimedOut: laserdisc.fs2.ConnectTimedOut.type                       = laserdisc.fs2.ConnectTimedOut
  final val WatchLost: laserdisc.fs2.WatchLost.type                                   = laserdisc.fs2.WatchLost
  final val TransactionLost: laserdisc.fs2.TransactionLost.type                       = laserdisc.fs2.TransactionLost
  final val WatchCleanupRefused: laserdisc.fs2.WatchCleanupRefused.type               = laserdisc.fs2.WatchCleanupRefused
  final val ConnectionSetupRefused: laserdisc.fs2.ConnectionSetupRefused.type         = laserdisc.fs2.ConnectionSetupRefused
  final val FeedCommandRefused: laserdisc.fs2.FeedCommandRefused.type                 = laserdisc.fs2.FeedCommandRefused
  final val CachingCommandRefused: laserdisc.fs2.CachingCommandRefused.type           = laserdisc.fs2.CachingCommandRefused
  final val CachedCommandRefused: laserdisc.fs2.CachedCommandRefused.type             = laserdisc.fs2.CachedCommandRefused
  final val ServerUnavailable: laserdisc.fs2.ServerUnavailable.type                   = laserdisc.fs2.ServerUnavailable
  final val CrossSlotRefused: laserdisc.fs2.CrossSlotRefused.type                     = laserdisc.fs2.CrossSlotRefused
  final val AcrossSlotsFailed: laserdisc.fs2.AcrossSlotsFailed.type                   = laserdisc.fs2.AcrossSlotsFailed
  final val EveryNodeCommandRefused: laserdisc.fs2.EveryNodeCommandRefused.type       = laserdisc.fs2.EveryNodeCommandRefused
  final val CommandInfoUnavailable: laserdisc.fs2.CommandInfoUnavailable.type         = laserdisc.fs2.CommandInfoUnavailable
  final val TrackingRefused: laserdisc.fs2.TrackingRefused.type                       = laserdisc.fs2.TrackingRefused
  final val SubscriptionInterrupted: laserdisc.fs2.SubscriptionInterrupted.type       = laserdisc.fs2.SubscriptionInterrupted
  final val ShardChannelMoved: laserdisc.fs2.ShardChannelMoved.type                   = laserdisc.fs2.ShardChannelMoved
  final val NotACluster: laserdisc.fs2.NotACluster.type                               = laserdisc.fs2.NotACluster
  final val NoInFlightRequest: laserdisc.fs2.NoInFlightRequest.type                   = laserdisc.fs2.NoInFlightRequest
  final val InvalidSocketAddress: laserdisc.fs2.InvalidSocketAddress.type             = laserdisc.fs2.InvalidSocketAddress
  final val ClientTerminated: laserdisc.fs2.ClientTerminated.type                     = laserdisc.fs2.ClientTerminated
  final val RequestTimedOut: laserdisc.fs2.RequestTimedOut.type                       = laserdisc.fs2.RequestTimedOut
}
