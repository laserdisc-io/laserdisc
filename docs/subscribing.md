# Subscribing

With pub/sub, clients publish messages to channels, and every client subscribed
to a channel receives them. A subscription needs a connection of its own, so
`RedisSubscriber` opens one. Keep using `RedisClient` for everything else,
including `publish`.

```scala mdoc:compile-only
import cats.effect.IO

import laserdisc.*
import laserdisc.redis_8_10.*
import laserdisc.auto.*
import laserdisc.fs2.*

val channels = OneOrMoreKeys.unsafeFrom(List(Key("orders")))

val listening: IO[Unit] =
  RedisSubscriber[IO].to("localhost", 6379, subscribe[String](channels)).use { messages =>
    messages.evalMap {
      case Right(message)   => IO.println(s"${message.channel}: ${message.value}")
      // a message that couldn't be read as a String: why, and the message as it came
      case Left(unreadable) => IO.println(s"couldn't read ${unreadable.message}: ${unreadable.error.getMessage}")
    }.compile.drain
  }
```

Once the resource is open, you receive everything published from then on.

Each message comes as a `Right`. One that can't be read as the type you asked
for comes as a `Left` of `Unreadable`, with why and the message as it came, and
the stream goes on.

| Method | What you receive | Available on |
| --- | --- | --- |
| `subscribe[A](channels)` | `Message(channel, value)` | Every server |
| `psubscribe[A](patterns)` | `PatternMessage(pattern, channel, value)` | Every server |
| `ssubscribe[A](channels)` | `ShardMessage(channel, value)` | Redis 7.0 and later, every Valkey, Dragonfly |
| `monitor` | `MonitorEvent(time, db, client, command)` | Every server |

To name these types, as in a `case`, import `laserdisc.protocol.Feed.*`.

Shard channels, for `ssubscribe`, live on one node of a cluster, and those of
one subscription must be in one slot. Connect to any node: the subscriber goes
on to the one that holds them. When the cluster moves their slot, the stream
fails with `ShardChannelMoved`, as messages may have been lost. To go on where
the slot went instead, open the subscription with
`RedisSubscriber[IO].resubscribing`: the stream gives `ShardChannelMoved` as an
`Unreadable` and goes on.

`monitor` shows every command from every client. It slows the server down, so
use it for debugging.

## What to expect

- **The channels are fixed.** You choose them when you open the subscription,
  and closing it unsubscribes. To listen to more, open another and merge the
  streams.
- **Use the stream while the subscription is open.** After that, it fails with
  `ClientTerminated`.
- **Opening fails if the server can't be reached.** A subscriber doesn't try
  again.
- **The stream fails if the connection drops**, or, except for `monitor`, if
  the server stops answering for 30 seconds. Messages published meanwhile are
  lost. Open a new subscription to carry on.
- **Anyone can publish anything.** To get any message as raw bytes, ask for
  `Bulk`. A message on a channel whose name isn't a valid `Key`, like the empty
  one, always comes as `Unreadable`.

If the server needs a password, pass it before the subscription, with the user
if there's one:

```scala mdoc:compile-only
import cats.effect.IO

import laserdisc.*
import laserdisc.redis_8_10.*
import laserdisc.auto.*
import laserdisc.fs2.*

val channels = OneOrMoreKeys.unsafeFrom(List(Key("orders")))

val subscription = RedisSubscriber[IO].to("localhost", 6379, Credentials("app", "secret"), subscribe[String](channels))
```

If the server refuses them, opening fails with `ConnectionSetupRefused`.

For TLS, start from `withTls`, with a `Tls` as for the [client](client.md):

```scala mdoc:compile-only
import cats.effect.IO

import laserdisc.*
import laserdisc.redis_8_10.*
import laserdisc.auto.*
import laserdisc.fs2.*

val channels = OneOrMoreKeys.unsafeFrom(List(Key("orders")))

val subscription =
  Tls.system[IO].flatMap(tls => RedisSubscriber[IO].withTls(tls).to("redis.example.com", 6380, subscribe[String](channels)))
```

## Knowing when keys change

Client tracking tells you when a key you've read changes, so you can keep a
local cache of it. On a [client speaking RESP3](client.md#resp2-and-resp3):

```scala mdoc:compile-only
import cats.effect.IO

import laserdisc.*
import laserdisc.redis_8_10.*
import laserdisc.fs2.*
import laserdisc.protocol.Feed.Invalidation

// forget drops keys from your cache, and forgetAll empties it
def track(redisClient: RedisClient3[IO], forget: Seq[Key] => IO[Unit], forgetAll: IO[Unit]): IO[Unit] =
  redisClient.send(client.tracking(servertypes.trackingOptions.here)) *>
    redisClient.invalidations.evalMap {
      case Right(Invalidation.Keys(keys)) => forget(keys)
      // after a command like FLUSHALL, after a reconnect, or for a notice that couldn't be read
      case Right(Invalidation.Everything) | Left(_) => forgetAll
    }.compile.drain
```

Each notice is `Right(Invalidation.Keys(keys))`, or
`Right(Invalidation.Everything)` when any key may have changed. Treat a
`Left`, a notice that couldn't be read, as `Everything`.

- **You get `Everything` after a reconnect**, as changes made meanwhile are
  unknown. The client turns tracking on again by itself.
- **You get `Everything` if you fall behind** by more than 1024 notices.
- **Start the stream before reading the keys you cache.** It only gets the
  notices that come once it's started. Each stream from `invalidations` gets
  every notice.
- **`caching` only applies to the next command**, so send them together:
  `redisClient.send(client.caching(true), get[String]("key"))`.
- **Tracking covers the whole client.** Everything any part of your program
  reads on it is tracked. To track only some reads, use a client of their own.
- **On Dragonfly**, `trackingOptions.here` takes only `optin`, `optout` and
  `noloop`.

### Tracking with RESP2

A client speaking RESP2 gets the notices on a subscriber:

```scala mdoc:compile-only
import cats.effect.IO

import laserdisc.*
import laserdisc.redis_8_10.*
import laserdisc.auto.*
import laserdisc.fs2.*
import laserdisc.protocol.Feed.Invalidation

// forget drops keys from your cache, and forgetAll empties it
def track(redisClient: RedisClient[IO], forget: Seq[Key] => IO[Unit], forgetAll: IO[Unit]): IO[Unit] =
  // the subscriber's connection gives its id, which the client's tracking sends the notices to
  RedisSubscriber[IO].identified("localhost", 6379, client.invalidations).use { case (id, notices) =>
    redisClient.send(client.tracking(servertypes.trackingOptions.redirect(id))) *>
      notices.evalMap {
        case Right(Invalidation.Keys(keys)) => forget(keys)
        // after a command like FLUSHALL, or for a notice that couldn't be read
        case Right(Invalidation.Everything) | Left(_) => forgetAll
      }.compile.drain
  }
```

The notices are the same as with RESP3, but:

- **A reconnect stops tracking.** The client logs a warning. Send
  `client.tracking` again, with the id of a subscriber that's still open, and
  don't trust your cache until then.
- **Notices stop if the subscriber's connection drops.** Its stream fails. Open
  a new subscriber, and send `client.tracking` with its id.
- **Dragonfly doesn't have it.** Use RESP3.
