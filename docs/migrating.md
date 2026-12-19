# Upgrading

## From 0.8

### Scan cursors

`SCAN`, `HSCAN`, `SSCAN`, `ZSCAN` and Dragonfly's `RM` take and give a
`Cursor`, as cursors go up to 18446744073709551615, past a `Long`:

```scala
// 0.8
scan(0L).flatMap(page => scan(page.cursor))

// 0.9
scan(Cursor.start).flatMap(page => scan(page.cursor))
```

To keep a cursor for later, store its `value`, and read it back with
`Cursor.from`. The loops, like `scanAll`, don't change.

### Hash scans

`hscan` and `hscanAll` read the values as the type you ask for, as `sscan`
does, and `hscan` gives a `Scan[KV[A]]` instead of a `ScanKV`. Ask for `Bulk`
to get the values as their bytes:

```scala
// 0.8
hscan("h", cursor).map(_.maybeValues)

// 0.9
hscan[String]("h", cursor).map(_.values)
```

### HyperLogLog

`pfadd` takes any values, like `sadd`, an empty one or a `Bulk` of bytes
included, and `pfmerge` takes one source or more, or none. Code passing keys
still compiles, but for `pfmerge`'s sources:

```scala
// 0.8
pfmerge(TwoOrMoreKeys.unsafeFrom(sources), "all")

// 0.9
pfmerge(OneOrMoreKeys.unsafeFrom(sources), "all")
```

`pfadd(key)`, with no elements, creates an empty one. `dragonfly_2_0` doesn't
have it, as Dragonfly refuses it.

### Reconnecting and resubscribing

`Reconnect` and the time `resubscribing` gives up after are checked like other
values: `from` gives a `Left` for one that can't be, and `unsafeFrom` throws.

```scala
// 0.8
RedisClient[IO].to("localhost", 6379, reconnect = Reconnect(500.millis, 30.seconds))
RedisSubscriber[IO].resubscribing(2.minutes)

// 0.9
RedisClient[IO].to("localhost", 6379, reconnect = Reconnect.unsafeFrom(500.millis, 30.seconds))
RedisSubscriber[IO].resubscribing(PosDuration.unsafeFrom(2.minutes))
```

### Memory stats

`memory.stats` gives each database's figures by `DbIndex` instead of `Int`:

```scala
// 0.8
stats.databases.get(0)

// 0.9
stats.databases.get(DbIndex(0))
```

### Decimal increments

`incrbyfloat`, and `hincrby` and `increx` with a decimal increment, take a
`FiniteDouble`, as every server refuses an infinite increment. They take 0
too, which reads the value as a number:

```scala
// 0.8
incrbyfloat("price", NonZeroDouble.unsafeFrom(change))

// 0.9
incrbyfloat("price", FiniteDouble.unsafeFrom(change))
```

### Whole-number increments

`incrby`, and `hincrby` with a whole number, take any `Long`, negatives and 0
included. `decrby` takes a `Decrement`: any `Long` but `Long.MinValue`, which
can't be subtracted without overflowing.

```scala
// 0.8
incrby[Long]("stock", PosLong.unsafeFrom(n))
decrby[Long]("stock", PosLong.unsafeFrom(n))

// 0.9
incrby[Long]("stock", n)
decrby[Long]("stock", Decrement.unsafeFrom(n))
```

### Dragonfly's geo radius

With `dragonfly_2_0`, a radius, width or height is a `PosDouble`, as Dragonfly
refuses 0. The other imports still take 0:

```scala
// 0.8
georadius("k", at, NonNegDouble.unsafeFrom(r), GeoUnit.kilometers)

// 0.9, with dragonfly_2_0
georadius("k", at, PosDouble.unsafeFrom(r), GeoUnit.kilometers)
```

### Caching with tracking

`client.caching` is gone. `cached` and `notCached` send `CLIENT CACHING`
together with the command it applies to, so nothing can come in between.

```scala
// 0.8
redisClient.send(client.caching(true), get[String]("key"))
redisClient.send(client.caching(false), get[String]("key"))

// 0.9
redisClient.send(get[String]("key").cached)
redisClient.send(get[String]("key").notCached)
```

Only reads have them: a write such as `set("key", "v").cached` doesn't compile.
When the server refuses `CLIENT CACHING`, the command fails with its error. A
`CLIENT CACHING` sent alone, as with `Protocol(...)`, fails with
`CachingCommandRefused` and isn't sent.

### What behaves differently

Your code compiles as it is, but:

- **On a cluster, a command the client can't route fails.** When it can't run
  `COMMAND INFO`, a command fails with `CommandInfoUnavailable` instead of
  going to any primary. See [Clusters](client.md#clusters).
- **`watch` fails while its keys' slot is moving**, with the server's `ASK`
  error. Try again later.
- **A name that isn't valid UTF-8 isn't read as a `Key`.** The command fails
  with `RESPDecErr`. See [Arguments](commands.md#arguments).
- **`invalidations` fails with `TrackingRefused`** when a server refuses to turn
  tracking on again after a reconnect: stop caching then. With RESP2, the new
  `trackingStops` tells you each time a reconnect stops tracking. See [Knowing
  when keys change](subscribing.md#knowing-when-keys-change).
- **`invalidations` fails with `ClientTerminated`** once the client is
  released, instead of waiting forever.
- **A dedicated client's `node(address)` waits its turn**, as the dedicated
  client's own commands do, and that wait counts towards its timeout.

## From 0.7

LaserDisc 0.8 needs Java 17 or newer.

### Imports

One import now gives the commands, their types, checked literals and the
client. Pick your server's version, or the oldest one you run:

```scala
// 0.7
import laserdisc._
import laserdisc.all._
import laserdisc.auto._
import laserdisc.fs2._

// 0.8
import laserdisc.redis_8_10.*
```

There are imports for Redis 6.2 to 8.10, Valkey 7.2 to 9.1 and Dragonfly 2.0.
For KeyDB, use `redis_6_2`. See [The version of your server](commands.md#the-version-of-your-server).

On Scala 2, don't also import `laserdisc._` or `laserdisc.fs2._`, and see
[Getting started](getting-started.md) for the `*` imports.

`laserdisc.strings`, `laserdisc.keys` and the other groups are gone: every
command comes with the version's import. The types of command options moved
too:

| 0.7 | 0.8 |
| --- | --- |
| `all.blocking.blpop`, `lists.blocking.blpop` | `blocking.blpop` |
| `strings` options, such as `strings.expiry` | `stringtypes`, as in `stringtypes.expiry` |
| `sortedsets` options | `sortedsettypes` |
| `servers` options | `servertypes` |

Using only `laserdisc-core`? The version imports come with `laserdisc-fs2`.
Make your own as shown in [Getting started](getting-started.md).

### Commands

Most commands are unchanged. These differ:

- Arguments written as `HList`s are tuples: `Protocol("CMD", a :: b :: HNil)`
  is `Protocol("CMD", a *: b *: EmptyTuple)`, and so are `hmget`'s types.
- `bitcount` and `pfcount` reply with a `NonNegLong`, and `bitpos` with an
  `Option[NonNegLong]`.
- `zscan` replies with each member and its score.
- `hvals` replies with a `Seq`.
- `bgsave` and `bgrewriteaof` reply with the server's message.
- `AUTH` and `SELECT` are gone: pass `credentials` and `database` when you
  [connect](client.md#logging-in-and-choosing-a-database). `QUIT` is gone: close
  the client.
- A blocking command's timeout is a `BlockingSeconds`, which can't be 0. To wait
  for as long as it takes, use `blocking.forever` on a [dedicated
  client](client.md#waiting-for-as-long-as-it-takes).
- `Show` and `Read` can't be extended. Use `Show.instance`, `contramap`,
  `Read.instance` or `map`: see [Your own types](commands.md#your-own-types).
- A cats `Show` no longer gives a LaserDisc `Show`.
- In `Protocol(...)`, `asC`, `opt` and `using` are gone. Use `as`, as in
  [Commands of your own](commands.md#commands-of-your-own).

### Types

- `Port` is now 1 to 65535, and `DbIndex` any number from 0.
- `ConnectionName` takes printable ASCII only.
- The aliases `|`, `==>` and `Protocol.Aux` are gone: use `Either`, `Read` and
  `Protocol`.

### The client

`RedisClient[IO].to(host, port)` works as before.

- `toNodes` takes a `NonEmptySet` of addresses, and tries each in turn.
- When the server runs as a cluster, the client now sends each command to the
  node that serves its keys. Pass `cluster = ClusterMode.Standalone` to keep
  sending everything to the server you give. See [Clusters](client.md#clusters).
- A reply bigger than 512 MiB fails with `ReplyTooBig`. To read bigger ones,
  pass `maxReplySize`: see [Reconnecting](client.md#reconnecting).

Errors you may match on:

- `ServerUnavailable` is now `ServerUnavailable(cause)`.
- `ServerTerminatedConnection` also has a `cause`.
- `ClientNotStartedProperly` is gone.

See [Errors](client.md#errors) for the rest.

### circe

Types with an `Encoder` and a `Decoder` are no longer stored as JSON on their
own. Store a `Json`, or choose the types to store as JSON:

```scala
implicit val userShow: Show[User]       = showAsJson[User]
implicit val userRead: Read[Bulk, User] = readAsJson[User]
```

See [JSON with circe](circe.md).

### The command line

The prompt takes Redis commands, as `redis-cli` does, instead of Scala code.
See [Command line](cli.md).
