# Subscribing

With pub/sub, clients publish messages to channels, and every client subscribed
to a channel receives them. A subscription needs a connection of its own, so
`RedisSubscriber` opens one. Keep using `RedisClient` for everything else,
including `publish`.

```scala mdoc:compile-only
import cats.effect.IO

import laserdisc.redis_8_10.*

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

The version's import gives these types too, to name them, as in a `case`.

Shard channels, for `ssubscribe`, live on one node of a cluster, and those of
one subscription must be in one slot. Connect to any node: the subscriber goes
on to the one that holds them. When the cluster moves their slot, the stream
fails with `ShardChannelMoved`, as messages may have been lost. To go on where
the slot went instead, see [keeping a subscription
going](#keeping-a-subscription-going).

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
  lost. Open a new subscription to carry on, or [keep it
  going](#keeping-a-subscription-going). Messages your stream hasn't taken yet
  wait in a queue. While the queue is full, the subscriber stops reading from
  the server, so it doesn't count that time: the 30 seconds start again once
  your stream takes a message.
- **Anyone can publish anything.** To get any message as raw bytes, ask for
  `Bulk`. A message on a channel whose name isn't a valid `Key`, like the empty
  one, always comes as `Unreadable`.

If the server needs a password, pass it before the subscription, with the user
if there's one:

```scala mdoc:compile-only
import cats.effect.IO

import laserdisc.redis_8_10.*

val channels = OneOrMoreKeys.unsafeFrom(List(Key("orders")))

val subscription = RedisSubscriber[IO].to("localhost", 6379, Credentials("app", "secret"), subscribe[String](channels))
```

If the server refuses them, opening fails with `ConnectionSetupRefused`.

For TLS, start from `withTls`, with a `Tls` as for the [client](client.md):

```scala mdoc:compile-only
import cats.effect.IO

import laserdisc.redis_8_10.*

val channels = OneOrMoreKeys.unsafeFrom(List(Key("orders")))

val subscription =
  Tls.system[IO].flatMap(tls => RedisSubscriber[IO].withTls(tls).to("redis.example.com", 6380, subscribe[String](channels)))
```

A message bigger than 512 MiB fails the stream with `ReplyTooBig`. With
`resubscribing`, the stream gives `SubscriptionInterrupted` instead, the
message is lost, and the subscription goes on. To allow bigger ones, up to
about 2 GiB, start from `withMaxReplySize`.

## Keeping a subscription going

Open the subscription with `resubscribing` to keep it going when its
connection drops, when the server stops answering, or when a cluster moves a
shard channel's slot. The subscriber subscribes again, on the server it was on,
on the one you opened it with, or on another node of the cluster, and the stream
goes on:

```scala mdoc:compile-only
import cats.effect.IO

import laserdisc.redis_8_10.*

val channels = OneOrMoreKeys.unsafeFrom(List(Key("orders")))

val listening: IO[Unit] =
  RedisSubscriber[IO].resubscribing.to("localhost", 6379, subscribe[String](channels)).use { messages =>
    messages.evalMap {
      case Right(message) => IO.println(s"${message.channel}: ${message.value}")
      // messages published while the subscriber was away are lost
      case Left(Unreadable(SubscriptionInterrupted(_) | ShardChannelMoved(_), _)) => IO.println("some messages were lost")
      case Left(unreadable) => IO.println(s"couldn't read ${unreadable.message}: ${unreadable.error.getMessage}")
    }.compile.drain
  }
```

- **The stream says where messages may have been lost**, with a `Left` of
  `Unreadable`: `SubscriptionInterrupted` when the connection was lost, and
  `ShardChannelMoved` when a shard channel's slot moved.
- **It tries until a server takes the subscription**, waiting 100
  milliseconds at first, then twice as long each time, up to 5 seconds. After
  60 seconds, it gives up and the stream fails with the last error. To give it
  more or less time, pass it:
  `resubscribing(PosDuration.unsafeFrom(2.minutes))`.
- **In a cluster, a failed primary's replica takes over** once the cluster
  notices, by default after 15 seconds. The subscription goes on there.
- **Opening still fails if the server can't be reached** the first time.
- **The subscription for [tracking with RESP2](#tracking-with-resp2) isn't
  kept going.** A new connection would have another id, and the notices would
  still go to the old one.

## Knowing when keys change

Client tracking tells you when a key you've read changes, so you can keep a
local cache of it. On a [client speaking RESP3](client.md#resp2-and-resp3):

```scala mdoc:compile-only
import cats.effect.IO

import laserdisc.redis_8_10.*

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
- **The stream fails with `TrackingRefused`** if a server refuses to turn
  tracking on again after a reconnect, as when an ACL rule changed. It gets
  `Everything` first. What you read isn't tracked any more, so stop caching. A
  stream started then fails too, until you send `client.tracking` again and
  the server agrees.
- **You get `Everything` if you fall behind** by more than 1024 notices.
- **Use the stream while the client is open.** Once it's released, the stream
  gets `Everything` and fails with `ClientTerminated`, and so does one started
  after.
- **Start the stream before reading the keys you cache.** It only gets the
  notices that come once it's started. Each stream from `invalidations` gets
  every notice.
- **With `optin`, send a read `cached`** to track its keys:
  `redisClient.send(get[String]("key").cached)`. **With `optout`, send it
  `notCached`** to leave them out. The server refuses either in the other
  mode. Only reads have them, as the server only tracks the keys a command
  reads: `set("key", "v").cached` doesn't compile. A command of your own needs
  [`asReadOnly`](commands.md#commands-of-your-own). Each sends `CLIENT CACHING` and the command together, as
  `CLIENT CACHING` only applies to the next command. On a cluster, both go to the node of the command's
  keys, and a command sent `acrossSlots` gets one before each part. While a
  slot moves, the node it moves to gets them in a transaction. If keys are
  watched then, the command fails with the server's `ASK` error instead, as
  the transaction would end the watch: send it again.
- **Tracking covers the whole client.** Everything any part of your program
  reads on it is tracked. To track only some reads, use a client of their own.
- **On Dragonfly**, `trackingOptions.here` takes only `optin`, `optout` and
  `noloop`.

### Tracking with RESP2

A client speaking RESP2 gets the notices on a subscriber:

```scala mdoc:compile-only
import cats.effect.IO

import laserdisc.redis_8_10.*

// forget drops keys from your cache, and forgetAll empties it
def track(redisClient: RedisClient[IO], forget: Seq[Key] => IO[Unit], forgetAll: IO[Unit]): IO[Unit] =
  // the subscriber's connection gives its id, which the client's tracking sends the notices to
  RedisSubscriber[IO].identified("localhost", 6379, client.invalidations).use { case (id, notices) =>
    redisClient.send(client.tracking(servertypes.trackingOptions.redirect(id))) *>
      notices
        .evalMap {
          case Right(Invalidation.Keys(keys)) => forget(keys)
          // after a command like FLUSHALL, or for a notice that couldn't be read
          case Right(Invalidation.Everything) | Left(_) => forgetAll
        }
        // tracking stopped as the client connected again
        .merge(redisClient.trackingStops.evalMap(_ => forgetAll))
        .compile
        .drain
  }
```

The notices are the same as with RESP3, but:

- **A reconnect stops tracking.** `trackingStops` gives a `TrackingRefused`
  each time, as the subscriber's id may be another connection's by then. Empty
  your cache, and send `client.tracking` again with the id of a subscriber
  that's still open. If your code reads `trackingStops` slowly, up to 16 stops
  wait for it and any more are dropped. Each one says the same thing, so you
  still find out tracking stopped.
- **`trackingStops` fails with `ClientTerminated`** once the client is
  released.
- **Notices stop if the subscriber's connection drops.** Its stream fails. Open
  a new subscriber, and send `client.tracking` with its id.
- **Dragonfly doesn't have it.** Use RESP3.
