# Client

`laserdisc-fs2` gives you `RedisClient`, which connects to a server and sends
commands.

## Connecting

`RedisClient[IO].to(host, port)` gives a `Resource`. The connection opens when
you use it and closes when you're done:

```scala mdoc:compile-only
import cats.effect.{IO, Resource}

import laserdisc.redis_8_10.*

val client: Resource[IO, RedisClient[IO]] = RedisClient[IO].to("localhost", 6379)
```

A client has one connection, or one to each node of a cluster, which your whole
program shares. Open it once and pass it around.

Write IPv6 addresses without brackets, such as `"::1"`.

## Sending commands

`send` takes from 1 to 22 commands and sends them together. You get one result
per command, in the same order:

```scala mdoc:compile-only
import cats.effect.IO

import laserdisc.redis_8_10.*

def setAndGet(client: RedisClient[IO]): IO[(Maybe[OK], Maybe[Option[PosInt]])] =
  client.send(set("a", 23), get[PosInt]("a"))
```

Each result is a `Maybe[A]`, which is an `Either[Throwable, A]`: a `Left` if
that command failed. See [Errors](#errors).

For more than 22 commands, join them with `*:` and end with `EmptyTuple`:

```scala mdoc:compile-only
import cats.effect.IO

import laserdisc.redis_8_10.*

def setAndGet(client: RedisClient[IO]): IO[Maybe[OK] *: Maybe[Option[PosInt]] *: EmptyTuple] =
  client.send(set("a", 23) *: get[PosInt]("a") *: EmptyTuple)
```

## Sending a list of commands

When you know the commands only once your program runs, such as one for each
key of a list, build them with `Protocols` and send them together:

```scala mdoc:compile-only
import cats.effect.IO

import laserdisc.redis_8_10.*

def getAll(client: RedisClient[IO], keys: List[Key]): IO[List[Maybe[Option[String]]]] =
  client.send(Protocols.traverse(keys)(key => Protocols(get[String](key))))
```

`Protocols(command)` is one command, with its result as `send` gives it.
`map`, `map2` and `zip` combine them, and `Protocols.traverse` and
`Protocols.sequence` make one of a list. With cats, `traverse` and the like
work too, as in `keys.traverse(key => Protocols(get[String](key)))`.

The commands go to the server in the order you combined them. On a cluster,
that's the order on each node: commands for different nodes can run in any
order. The timeout is for all of them, as for any `send`.

## Timeouts

A `send` times out after 20 seconds. To choose another timeout, pass it after
the commands:

```scala mdoc:compile-only
import cats.effect.IO
import scala.concurrent.duration.*

import laserdisc.redis_8_10.*

def quickGet(client: RedisClient[IO]): IO[Maybe[Option[String]]] =
  client.send(get[String]("a"), 2.seconds)
```

A `send` that times out fails with `RequestTimedOut`. Its commands that weren't
sent yet aren't sent, but those already sent may have run.

## Errors

A command that fails gives a `Left` with one of these:

| Error | What happened |
| --- | --- |
| `Err` | The server replied with an error, such as `WRONGTYPE`. |
| `RESPDecErr` | The reply couldn't be read as the type you asked for. |
| `ServerUnavailable` | The server couldn't be reached: see [Reconnecting](#reconnecting). |
| `ConnectionSetupRefused` | The server refused the password, the database or RESP3: see [Logging in](#logging-in-and-choosing-a-database). |
| `ServerTerminatedConnection` | The connection closed before the reply came. |
| `ServerNotResponding` | The server stopped replying, so the client closed the connection. |
| `UnreadableReply` | A reply couldn't be read, so the client closed the connection. |
| `ReplyTooBig` | A reply was bigger than `maxReplySize`, so the client closed the connection: see [Reconnecting](#reconnecting). |
| `WatchLost` | The connection a transaction's keys were watched on is gone: see [Transactions](commands.md#transactions). |
| `TransactionLost` | The connection of a transaction typed one command at a time, as at the [command line](cli.md), is gone. Commands until `EXEC` or `DISCARD` fail with this and aren't sent. |
| `WatchCleanupRefused` | As `WatchLost`, and the server also refused to end the watch. None of the transaction ran. |
| `FeedCommandRefused` | Commands such as `SUBSCRIBE` and `MONITOR` need a [subscriber](subscribing.md). It isn't sent. |
| `CachedCommandRefused` | A command such as `WATCH`, `MULTI` or `SUBSCRIBE`, built with `Protocol(...).asReadOnly`, was sent `cached` or `notCached`, which only apply to reads. It isn't sent. |
| `CachingCommandRefused` | `CLIENT CACHING` sent alone could apply to another command: send that command `cached` or `notCached`. It isn't sent. |
| `CrossSlotRefused` | The command's keys are in different slots of a cluster. It isn't sent: see [Clusters](#clusters). |
| `AcrossSlotsFailed` | A part of a command sent across slots failed, and the other parts may have run: see [Clusters](#clusters). |
| `EveryNodeCommandRefused` | The command is meant for every node of a cluster. It isn't sent: see [Clusters](#clusters). |
| `CommandInfoUnavailable` | The client couldn't run `COMMAND INFO` on a cluster, so it can't tell where the command goes. It isn't sent: see [Clusters](#clusters). |
| `NotACluster` | The client was opened with `ClusterMode.Cluster()`, and the server doesn't run as a cluster. |

Each error's message says why.

The whole `send` fails with `RequestTimedOut` when it times out, and with
`ClientTerminated` when the client is closed.

## RESP2 and RESP3

Servers speak RESP2, and from Redis 6 also RESP3, which a few features need,
such as [tracking keys](subscribing.md#knowing-when-keys-change).
`RedisClient[IO]` speaks RESP2. To speak RESP3, use `RedisClient.resp3`:

```scala mdoc:compile-only
import cats.effect.{IO, Resource}

import laserdisc.redis_8_10.*

val client: Resource[IO, RedisClient3[IO]] = RedisClient.resp3[IO].to("localhost", 6379)
```

Other commands work the same with either. `RedisClient[IO]` and
`RedisClient.resp2[IO]` give a `RedisClient2[IO]`.

A command that needs RESP3 only compiles when sent on a `RedisClient3`. So in
code that sends one, take a `RedisClient3[IO]`, not a `RedisClient[IO]`.
Otherwise you get an error such as:

```
client.tracking(servertypes.trackingOptions.here) needs RESP3: open the client with RedisClient.resp3, and take a RedisClient3 where you send it
```

The same goes for `Protocols` with such a command among them. Their type says
so: `Protocols[RESPVersion.RESP3, A]`, rather than `Protocols[RESPVersion, A]`.

Servers older than Redis 6 refuse RESP3, and commands then fail with
`ConnectionSetupRefused`.

## Logging in and choosing a database

Pass `credentials` for a password, and `database` for a database other than 0:

```scala mdoc:compile-only
import cats.effect.{IO, Resource}

import laserdisc.redis_8_10.*

val client: Resource[IO, RedisClient[IO]] =
  RedisClient[IO].to("localhost", 6379, credentials = Some(Credentials("app", "secret")), database = Some(DbIndex(2)))
```

`Credentials("secret")`, with only a password, logs in as the default user.
User names and passwords are `Key`s, strings that can't be empty. To turn a
`String` into one, use `Key.from`, which gives a `Left` if it's empty:

```scala mdoc:compile-only
import laserdisc.redis_8_10.*

def credentials(user: String, password: String): Either[String, Credentials] =
  for {
    name   <- Key.from(user)
    secret <- Key.from(password)
  } yield Credentials(name, secret)
```

Don't send `AUTH` or `SELECT` yourself: the client logs in and selects the
database on every connection it opens, and a new connection wouldn't have them.

If the server refuses the password or the database, every command fails with
`ConnectionSetupRefused`. If it refuses only for now, as while it loads its
data, the client tries again.

## Connecting with TLS

Pass `tls`. `Tls.system` trusts what your system trusts, as for a hosted Redis:

```scala mdoc:compile-only
import cats.effect.{IO, Resource}

import laserdisc.redis_8_10.*

val client: Resource[IO, RedisClient[IO]] =
  Tls.system[IO].flatMap(tls => RedisClient[IO].to("redis.example.com", 6380, tls = Some(tls)))
```

The server's certificate has to be signed by one you trust, and be for the host
you connect to, so connect with the name on the certificate. If it isn't, the
client sends nothing: commands fail, and the client logs why and tries again.

To trust a certificate authority of your own, give `Tls` an fs2 `TLSContext`
that trusts it. On the JVM, one comes from a Java key store:

```scala mdoc:compile-only
import cats.effect.{IO, Resource}
import fs2.io.file.Path
import fs2.io.net.Network

import laserdisc.redis_8_10.*

val client: Resource[IO, RedisClient[IO]] =
  Resource
    .eval(Network[IO].tlsContext.fromKeyStoreFile(Path("truststore.jks"), "changeit".toCharArray, "changeit".toCharArray))
    .flatMap(context => RedisClient[IO].to("redis.internal", 6380, tls = Some(Tls(context))))
```

If the server asks for a client certificate, put yours, with its key, in the
same key store. On Scala.js and Scala Native, see
[fs2's TLS documentation](https://fs2.io/#/io?id=tls).

To connect with a name the certificate doesn't have, pass
`Tls(context, checkServerName = false)`. Any server with a certificate you
trust could then pose as yours.

On Scala Native, TLS needs s2n-tls: see [Platform notes](platform-notes.md).

## Several servers

`RedisClient[IO].toNodes` takes a set of addresses. The client uses one server
at a time. It moves to the next when it can't reach one, or loses the
connection with commands waiting:

```scala mdoc:compile-only
import cats.data.NonEmptySet
import cats.effect.{IO, Resource}

import laserdisc.redis_8_10.*

val client: Resource[IO, RedisClient[IO]] =
  RedisClient[IO].toNodes(NonEmptySet.of(RedisAddress("redis-1", 6379), RedisAddress("redis-2", 6379)))
```

Servers are tried by host, then port: `redis-10` comes before `redis-2`. For
another order, build the set with an `Order` of your own. When none can be
reached, the client waits and tries again, as in [Reconnecting](#reconnecting).

`toNodes` takes `credentials`, `database`, `tls` and `reconnect` too, for every
server.

It doesn't use Redis Sentinel: give it the servers' own addresses. For a
cluster, see [Clusters](#clusters).

## Clusters

The first command finds out whether the server runs as a cluster. If it does,
the client sends each command to the primary that serves its keys, and follows
the cluster when keys move. Give `to` any node, or `toNodes` several to start
from.

When a node can't be reached, the client asks another node where each slot is
served now. Commands that weren't sent go there. Commands that were sent and
got no reply fail, as they may have run.

The client also asks every minute, so it finds nodes that joined or left the
cluster. Pass `cluster = ClusterMode.Detect(refreshSlotsEvery = Some(30.seconds))`
to ask more or less often, or `None` to ask only when a node moves keys or
can't be reached.

To send every command to the server you give, as to one on its own, pass
`cluster = ClusterMode.Standalone`. With `ClusterMode.Cluster()`, commands fail
with `NotACluster` when the server doesn't run as one.

The client runs `CLUSTER SLOTS` to find out, and `COMMAND INFO` to find each
command's keys, so with ACLs, let the user run both. If `CLUSTER SLOTS` is
refused, the client takes the server as one on its own and logs a warning. If
`COMMAND INFO` is refused, the client can't tell where a command goes, so it
fails with `CommandInfoUnavailable` and isn't sent. The next send asks again.

A command's keys must be in one slot. Keys with the same tag, the part between
`{` and `}`, share a slot, as `{user1}:name` and `{user1}:email` do. A command
whose keys are in different slots fails with `CrossSlotRefused`, and isn't
sent. So does a transaction whose keys aren't in the slot of the keys watched
for it. A watched transaction goes to the node the keys were watched on: if
their slot has moved since, the node refuses it, and if the node has left the
cluster, it fails with `WatchLost`. Either way, none of it runs. While their
slot is moving, `watch` fails with the server's `ASK` error: try again later.

`MGET`, `MSET`, `DEL`, `UNLINK`, `EXISTS` and `TOUCH` can be sent across slots
instead. Add `.acrossSlots`, and the client sends one command for each slot,
each to the primary that serves it. You get one reply, as from the whole
command: `MGET`'s values in the order of the keys, the counts of the others
added up, and `MSET`'s `OK` once every part replied `OK`:

```scala mdoc:compile-only
import cats.effect.IO

import laserdisc.redis_8_10.*

def both(client: RedisClient[IO]): IO[Maybe[(Option[String], Option[String])]] =
  client.send(mget[Option[String], Option[String]]("user1:name", "user2:name").acrossSlots)
```

The parts don't run as one command. Another client can see some of them done
and not the others. When a part fails, the command fails with
`AcrossSlotsFailed`, which says the slot, and the other parts may have run. A
server that isn't a cluster gets the command as it is.

Some commands are meant for every node, such as `DBSIZE`, `KEYS`, `FLUSHALL`,
`SCRIPT LOAD` and `CONFIG SET`. Redis and Valkey say which, and those fail with
`EveryNodeCommandRefused`. Send them to each primary with `node`:

```scala mdoc:compile-only
import cats.effect.IO
import cats.syntax.all.*

import laserdisc.redis_8_10.*

def keysOnEachPrimary(client: RedisClient[IO]): IO[List[Maybe[NonNegLong]]] =
  client.primaries.flatMap(_.traverse(primary => client.node(primary).send(dbsize)))
```

`primaries` gives the nodes that serve the slots. `node(address)` gives a
client of that node alone: what you send goes there as it is. It can be a
replica. A dedicated client's `node(address)` sends one command at a time with
it.

`CLIENT SETNAME`, `CLIENT TRACKING` and `READONLY` set the connection to every
node. If a node refuses, the send fails with its error, and the nodes that
agreed keep the setting: send it again, or undo it. [Tracking](subscribing.md#knowing-when-keys-change) notices come from
every node. A dedicated client routes its commands too, `blocking.forever`
ones included.

Commands go to primaries. To read from replicas instead, pass
`cluster = ClusterMode.Detect(readFrom = ReadFrom.Replica)`: a command that
only reads goes to a replica of the primary that serves its keys, each replica
in turn, or to the primary when there's none or it can't be reached. A replica
can be behind its primary, so a read may not see a write you just made. Keys
read while watched for a transaction are read from the primary.

```scala mdoc:compile-only
import cats.effect.{IO, Resource}

import laserdisc.redis_8_10.*

val readingFromReplicas: Resource[IO, RedisClient[IO]] =
  RedisClient[IO].to("localhost", 6379, cluster = ClusterMode.Detect(readFrom = ReadFrom.Replica))
```

KeyDB and Dragonfly don't say which commands are meant for every node, so
nothing is refused there. On Dragonfly,
only a command's first key chooses its node.

## Reconnecting

When the connection drops, commands waiting for a reply fail at once, such as
with `ServerTerminatedConnection`. They may have run on the server. The client
connects again, and sends the commands that weren't sent yet on the new
connection. The rest of a `send` that was partly sent fails.

The new connection logs in and selects the database again. It also gets back
the name set with `client.setname` or `hello`, `readonly`, and tracking on a
RESP3 client. If the server refuses one, the connection carries on without
it, and the client logs which one, never its values. Tracking with RESP2 isn't
turned on again: see
[Knowing when keys change](subscribing.md#knowing-when-keys-change).

If the server can't be reached, the client waits before trying again: 100
milliseconds at first, twice as long each time, up to 5 seconds. Meanwhile,
commands fail at once with `ServerUnavailable`. To wait differently, pass a
`Reconnect` with the first and the longest wait:

```scala mdoc:compile-only
import cats.effect.{IO, Resource}
import scala.concurrent.duration.*

import laserdisc.redis_8_10.*

val patient: Resource[IO, RedisClient[IO]] =
  RedisClient[IO].to("localhost", 6379, reconnect = Reconnect.unsafeFrom(500.millis, 30.seconds))
```

The first wait must be more than 0, and the longest at least the first.
`unsafeFrom` throws for waits that aren't, and `Reconnect.from` gives a `Left`
instead.

The client also reconnects when the server stops replying for longer than a
`send`'s timeout.

Connecting gives up after 10 seconds, and commands then fail with
`ServerUnavailable`. To choose another limit, pass `connectTimeout`:

```scala mdoc:compile-only
import cats.effect.{IO, Resource}
import scala.concurrent.duration.*

import laserdisc.redis_8_10.*

val client: Resource[IO, RedisClient[IO]] = RedisClient[IO].to("localhost", 6379, connectTimeout = 2.seconds)
```

To change the 8 MiB buffer that holds replies, pass `receiveBufferSizeBytes`.
On Scala.js, Node.js chooses it.

A reply bigger than 512 MiB closes its connection, and the commands waiting on
it fail with `ReplyTooBig`. The size is the reply's as the server sends it, so a
value of 512 MiB, or an array whose values add up to it, is a little bigger. To
read bigger replies, up to about 2 GiB, pass `maxReplySize`:

```scala mdoc:compile-only
import cats.effect.{IO, Resource}

import laserdisc.redis_8_10.*

// 1 GiB
val client: Resource[IO, RedisClient[IO]] = RedisClient[IO].to("localhost", 6379, maxReplySize = 1073741824)
```

## Loops

Some commands are sent again and again: `SCAN` until the server is done,
`XRANGE` a page at a time, and `XREAD` to follow a stream. For these there are
loops: `scanAll`, `hscanAll`, `hscannovaluesAll`, `sscanAll`, `zscanAll`,
`zscannoscoresAll`, `xrangeAll`, `xrevrangeAll`, `blocking.xreadFollow` and
`blocking.xreadgroupFollow`. `stream` runs one and gives you its values as a
`Stream`:

```scala mdoc:compile-only
import cats.effect.IO
import fs2.Stream

import laserdisc.redis_8_10.*

def userKeys(client: RedisClient[IO]): Stream[IO, Key] =
  client.stream(scanAll("user:*"))
```

Each command waits for the reply to the one before. A failed command fails the
stream. Each command gets the default timeout, or the one you pass after the
loop.

To make your own, give `Loop` where to start, the command to send, and what to
do with the reply: its values, and where to go next, or `None` to stop. This
one reads a list 100 items at a time:

```scala mdoc:compile-only
import laserdisc.redis_8_10.*

def wholeList(key: Key): Loop[String] =
  Loop(0L)(start => lrange[String](key, Index.unsafeFrom(start), Index.unsafeFrom(start + 99))) { (start, page) =>
    page -> (if (page.size < 100) None else Some(start + 100))
  }
```

## Blocking commands

Commands under `blocking` wait on the server for something to happen. Their
wait is added to the timeout, so `blpop` with 30 seconds can take up to 50:

```scala mdoc:compile-only
import cats.effect.IO

import laserdisc.redis_8_10.*

val jobs = OneOrMoreKeys.unsafeFrom(List(Key("jobs")))

// the wait is in seconds and can have a fraction, so it's written 30.0: None if no job came in that time
def nextJob(client: RedisClient[IO]): IO[Maybe[Option[KV[String]]]] =
  client.send(blocking.blpop[String](jobs, 30.0))
```

The wait is from 0.002 seconds to 4294967 seconds, about 50 days. To wait with
no limit, see [below](#waiting-for-as-long-as-it-takes).

`WAIT`, `MIGRATE` and `CLUSTER SETSLOT` get their wait added too. `SHUTDOWN`
gets 10 seconds: if your server waits longer for its replicas, give it a longer
timeout.

While a command waits, the other commands on that client wait too, and may time
out. Give blocking commands, and loops that follow streams, a client of their
own.

### Waiting for as long as it takes

Use the commands under `blocking.forever`, on a dedicated client. It sends one
command at a time, so it's for one caller. It sends other commands too. A
command waits for the one before it to return, and that wait counts towards its
timeout:

```scala mdoc:compile-only
import cats.effect.IO

import laserdisc.redis_8_10.*

val jobs = OneOrMoreKeys.unsafeFrom(List(Key("jobs")))

RedisClient[IO].dedicated("localhost", 6379).use { client =>
  client.send(blocking.forever.blpop[String](jobs)).flatMap(job => IO.println(job))
}
```

These commands have no timeout. To stop waiting, cancel the command: the client
closes the connection, and the next command opens a new one. The client from
`to` doesn't compile with them.

A pop such as `blpop` that's cancelled can lose its item. If items mustn't be
lost, move them to a list of your own with `blmove`, and remove them once
they're done.

If the server's machine goes away without closing the connection, the command
only fails when the system gives up on the connection: after about two hours on
Linux and macOS.

## Speed

Cats Effect records where each step of your program comes from, so that an
error's stack trace shows where it started. This takes time on every step. In
our benchmarks, with it off, a command took about 3% less time, and a client
sent up to 16% more commands when many were sent at once.

To turn it off on the JVM, start your program with
`-Dcats.effect.tracing.mode=none`. On Scala.js and Scala Native, set the
environment variable `CATS_EFFECT_TRACING_MODE` to `none`. Errors then show
less of where they started. See
[Cats Effect's tracing](https://typelevel.org/cats-effect/docs/tracing).

## Logging

The client logs through [log-effect](https://github.com/laserdisc-io/log-effect).
To see its logs, define an implicit `LogWriter`, such as
`SyncLogWriter.consoleLogUpToLevel(LogLevels.Info)`. Without one, it logs
nothing.

At info, it logs its connections and their failures. At trace, it also logs
each command's name, each reply's kind and size, and each error's code, but
never their values or an error's message, which can be passwords or your data.
