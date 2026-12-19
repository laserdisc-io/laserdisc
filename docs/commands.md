# Commands

A command is a `Protocol[A]`, where `A` is the type of its reply. Building one
sends nothing: you send it with a [client](client.md).

```scala mdoc:compile-only
import laserdisc.redis_8_10.*

val setA: Protocol[OK]             = set("a", 23)
val getA: Protocol[Option[PosInt]] = get[PosInt]("a")
```

`laserdisc.redis_8_10.*` gives you every command of Redis 8.10. Use the import
for your server: see [The version of your server](#the-version-of-your-server).

To import only one family of commands, add its name:

| Family | Import |
| --- | --- |
| Strings | `laserdisc.redis_8_10.strings.*` |
| Streams | `laserdisc.redis_8_10.streams.*` |
| Keys | `laserdisc.redis_8_10.keys.*` |
| Hashes | `laserdisc.redis_8_10.hashmaps.*` |
| Arrays, from Redis 8.8 | `laserdisc.redis_8_10.arrays.*` |
| Lists | `laserdisc.redis_8_10.lists.*` |
| Sets | `laserdisc.redis_8_10.sets.*` |
| Sorted sets | `laserdisc.redis_8_10.sortedsets.*` |
| Geospatial | `laserdisc.redis_8_10.geo.*` |
| HyperLogLog | `laserdisc.redis_8_10.hyperloglog.*` |
| Publish | `laserdisc.redis_8_10.publish.*` |
| Transactions | `laserdisc.redis_8_10.transaction.*` |
| Scripting | `laserdisc.redis_8_10.scripting.*` |
| Connection | `laserdisc.redis_8_10.connection.*` |
| Server | `laserdisc.redis_8_10.server.*` |
| Cluster | `laserdisc.redis_8_10.cluster.*` |
| Blocking commands of lists, sorted sets and streams | `laserdisc.redis_8_10.blocking.*` |
| Blocking commands with no time limit: see [Client](client.md#waiting-for-as-long-as-it-takes) | `laserdisc.redis_8_10.blocking.forever.*` |
| Dragonfly's own commands: see [Dragonfly](#dragonfly) | `laserdisc.dragonfly_2_0.dragonfly.*` |

Commands that share their first word, such as `CLIENT LIST` and `ACL SETUSER`,
are in a group named after it: `client.list`, `acl.setuser(user, rules)`. In
`redis_8_10`, the groups are `acl`, `backup`, `client`, `command`, `config`,
`function`, `hotkeys`, `latency`, `memory`, `migration`, `module`, `obj`,
`pubsub`, `ro`, `script` and `slowlog`. `obj` is `OBJECT`, `migration` is
`CLUSTER MIGRATION`, and `ro` has `GEORADIUS_RO` and `GEORADIUSBYMEMBER_RO`.
Valkey from 8.1 also has `commandlog`. Older versions have only the groups they
have commands for.

The other commands of `CLUSTER`, `XGROUP` and `XINFO` are one word each, such as
`clusterinfo`, `keyslot`, `xgroupcreate` and `xinfostream`.

To find a command's name and arguments, see the
[API documentation](https://javadoc.io/doc/io.laserdisc/laserdisc-core_3/latest/index.html):
the commands of `redis_8_10`, for example, are the members of
`laserdisc.redis_8_10`. The client is under
[laserdisc-fs2](https://javadoc.io/doc/io.laserdisc/laserdisc-fs2_3/latest/index.html).

## Arguments

Arguments have types that only accept valid values. A `Key` is a string that
isn't empty, a `PosInt` an `Int` above zero, and a `Port` an `Int` from 1 to
65535.

Keys and other names are sent as UTF-8 text, so a `Key` can't hold half a
character. A name that isn't valid UTF-8, written by another client, isn't
read as a `Key`: the command fails with `RESPDecErr`, as the text it would be
read as can be another key's name. To leave such keys out of `SCAN` and
`KEYS`, use a pattern that doesn't match them, or keep them in a database of
their own.

You can pass literals directly. They're checked when your code compiles, so
this doesn't compile:

```scala
set("", 23) // doesn't compile: a key can't be empty
```

The literals in a pair written out, as `"name" -> "ada"`, are checked too:

```scala mdoc:compile-only
import laserdisc.redis_8_10.*

// XADD events * name ada city rome
val added = xadd("events", "name" -> "ada", "city" -> "rome")
```

For values only known when your program runs, use `from`, which gives an
`Either` with an error message on the left:

```scala mdoc:compile-only
import laserdisc.redis_8_10.*

def keyOf(name: String): Either[String, Key] = Key.from(name)
```

`unsafeFrom` gives the value directly, and throws an `IllegalArgumentException`
if it isn't valid. `.value` gives the plain value back.

A command's options are in its family's `types` object, such as `stringtypes`
for strings or `servertypes` for the server:

```scala mdoc:compile-only
import laserdisc.redis_8_10.*

// SET a 2 IFEQ 1: set a to 2 only if its value is 1
val setIfOne = set("a", 2, stringtypes.ifEq(1))
```

The rules of `ACL SETUSER` start from `servertypes` too, added one after the
other, and the server applies them in that order. Where they start depends on
the import:

| Import | Start from | Which adds |
| --- | --- | --- |
| Redis 6.2 | `aclRules` | |
| Redis 7.0 and later, Valkey up to 9.0 | `aclSelectorRules` | `selector`, more permissions built from `aclSelector` |
| Valkey 9.1 | `aclDatabaseRules` | the databases a user may use, and selectors built from `aclDatabaseSelector` |
| Dragonfly | `aclDragonflyRules` | |

For example, with a selector:

```scala mdoc:compile-only
import laserdisc.redis_8_10.*

// ACL SETUSER app on >secret ~app:* +get +set ("~logs:*" "+xadd"): app reads and writes its keys, and may also add to its logs
val app = acl.setuser(
  "app",
  servertypes.aclSelectorRules.on
    .password("secret")
    .keys("app:*")
    .allow("get")
    .allow("set")
    .selector(servertypes.aclSelector.keys("logs:*").allow("xadd"))
)
```

## Replies

You choose the type a reply is read as: `get[PosInt]("a")` reads the value at
`a` as a `PosInt`, and `get[String]("a")` as a `String`. If the reply can't be
read as that type, you get an error, not a wrong value. If the key doesn't
exist, `get` gives `None`.

Replies come in a few kinds: `Str` is a short status such as `OK`, `Bulk` a
string, `Num` an integer, `Arr` an array, `Err` an error, and `NullBulk` and
`NilArr` are nil. You need them to read a type of your own, and for scripts.

A [client speaking RESP3](client.md#resp2-and-resp3) also gets `Dict`, a map,
`Uniq`, a set, `Dbl`, a decimal, `Bool`, `BigNum`, a big integer, `Verbatim`,
text, and `NullReply`, nil. Commands read them into the same types as before.
To read your own, `OrNull[Bulk]` is a string or RESP3's nil, as `OrNullBulk[Bulk]`
is under RESP2.

## Your own types

To store values of your own types, give a `Show` to write them and a `Read` to
read them back:

```scala mdoc:compile-only
import laserdisc.redis_8_10.*

final case class UserId(value: Long)

// written as the Long it holds, and read back from one
implicit val userIdShow: Show[UserId]       = Show[Long].contramap(_.value)
implicit val userIdRead: Read[Bulk, UserId] = Read[Bulk, Long].map(UserId(_))

val save = set("user", UserId(42L))
val load = get[UserId]("user")
```

`contramap` writes a value as another type is written, and `map` reads it as
another type is read. `Show.instance` writes it as any text you like.
`Read.instance` reads the reply yourself, and fails with a `RESPDecErr` when it
doesn't fit:

```scala mdoc:compile-only
import laserdisc.redis_8_10.*

final case class Score(points: Long)

// a score can't be negative: a stored one that is fails to read, saying why
implicit val scoreRead: Read[Bulk, Score] = Read.instance { bulk =>
  Read[Bulk, Long].read(bulk).flatMap { n =>
    if (n >= 0) Right(Score(n)) else Left(RESPDecErr(s"a score can't be negative, but was $n"))
  }
}
```

## Commands of your own

To send a command LaserDisc doesn't have, such as a module's, build it with
`Protocol`: its name and arguments, then the kind of reply and the type to read
it as:

```scala mdoc:compile-only
import laserdisc.redis_8_10.*

// KeyDB's EXPIREMEMBER: the member old of the set tags expires in 10 seconds, with 1 if it was there to expire
val expireMember: Protocol[Long] = Protocol("EXPIREMEMBER", "tags" *: "old" *: 10 *: EmptyTuple).as[Num, Long]
```

Each argument is written with its `Show`.

A [client speaking RESP3](client.md#resp2-and-resp3) reads the reply the same
way, unless the command replies differently under RESP3. Then give the RESP3
kind with `whenRESP3`:

```scala mdoc:compile-only
import laserdisc.redis_8_10.*

// pairs under RESP2, and a map under RESP3
val config: Protocol[Map[String, String]] =
  Protocol("CONFIG", "GET" *: "maxmemory*" *: EmptyTuple)
    .as[Arr.OfPairs[Bulk, Bulk], Map[String, String]]
    .whenRESP3[Dict.Of[Bulk, Bulk]]
```

To read the reply with a `RESPRead` of your own, pass it: `as(using reader)`,
and `whenRESP3(using reader)`.

For a command that only works with RESP3, use `asRESP3` instead of `as`: only a
client speaking RESP3 then sends it.

For a command that reads keys without changing them, use `asReadOnly` instead
of `as`, or `asReadOnlyRESP3` instead of `asRESP3`. Like LaserDisc's own reads,
it can then be sent [`cached` or `notCached`](subscribing.md#knowing-when-keys-change):

```scala mdoc:compile-only
import laserdisc.redis_8_10.*

// RedisJSON's JSON.GET, with its key tracked
val user: Protocol[String] = Protocol("JSON.GET", "user:1").asReadOnly[Bulk, String].cached
```

## Hashes

You can store a case class in a hash, a field for each of its fields, and read
it back:

```scala mdoc:compile-only
import laserdisc.redis_8_10.*

final case class User(name: String, age: Int, email: Option[String])

val save = hset("user:1", User("ada", 36, None))
val load = hgetall[User]("user:1")
```

Fields are found by name, so their order doesn't matter, and other fields in the
hash are ignored. An `Option` field that's `None` isn't written, and one missing
from the hash is read as `None`. Any other missing field is an error naming it.

Each field's type needs a `Show`, including one that is itself a case class or a
tuple.

`hgetall` also reads a hash as a `Map`, like `hgetall[Map[Key, String]]`, or as
pairs, like `hgetall[Seq[(Key, Int)]]`.

`hmget` reads the fields you name, each as its own type. Use an `Option` for a
field that may be missing: any other missing field is an error naming it:

```scala mdoc:compile-only
import laserdisc.redis_8_10.*

val profile: Protocol[(Int, Option[String])] = hmget[Int, Option[String]]("user:1", "age", "email")
```

When the fields are in a list, pass them as `OneOrMoreKeys` and give the types
as a tuple:

```scala mdoc:compile-only
import laserdisc.redis_8_10.*

val fields  = OneOrMoreKeys.unsafeFrom(List(Key("age"), Key("email")))
val profile = hmget[Int *: Option[String] *: EmptyTuple](Key("user:1"), fields)
```

`mget` works the same for keys, and can also read them into a `Seq`, like
`mget[Seq[Option[Int]]](keys)`.

## Scripts

A script can return anything, so `eval`, `evalsha` and `fcall` take two types:
the kind of reply, and the type to read it as. The keys and the arguments are
the script's `KEYS` and `ARGV`. Any value with a `Show`, such as a number or a
string, can be an argument:

```scala mdoc:compile-only
import laserdisc.redis_8_10.*

val keys = OneOrMoreKeys.unsafeFrom(List(Key("a"), Key("b")))
val args = OneOrMore.unsafeFrom(List[Value](1, "two"))

// a number
val count: Protocol[Long] = eval[Num, Long]("return #KEYS + #ARGV", keys, args)
// a table of numbers
val counts: Protocol[Seq[Long]] = eval[Arr.Of[Num], Seq[Long]]("return {#KEYS, #ARGV}", keys, args)
// a string, or nil
val value: Protocol[Option[String]] = eval[OrNullBulk[Bulk], Option[String]]("return redis.call('GET', KEYS[1])", keys)
// always nil
val done: Protocol[Unit] = evalargs[NullBulk, Unit]("redis.log(redis.LOG_NOTICE, ARGV[1])", args)
```

What the script returns comes as one of these kinds:

| The script returns | The reply is |
| --- | --- |
| A number | `Num`, cut to a whole number: return a string for a decimal |
| A string | `Bulk` |
| A table | `Arr`, with the table's elements up to the first nil |
| `true` | `Num`, 1 |
| `false` or `nil` | `NullBulk`, nil |
| `redis.status_reply(...)` | `Str` |
| `redis.error_reply(...)` | `Err`, which gives a `Left` |

On Dragonfly, a decimal comes as a `Bulk`, such as `"3.7"`, and a table keeps
its nils, as `NullBulk`s.

When the script may return nil, say so in the kind: `OrNullBulk[Bulk]` for a
string, `OrNullBulk[Num]` for a number, and `OrNilArr[Arr.Of[Num]]` for a table.
Then read it as an `Option`.

Under RESP3, `false` and `nil` come as `NullReply`. On Dragonfly, a decimal
comes as a `Dbl`, and a table's nils as `NullReply`s. Give the RESP3 kind with
`whenRESP3`, as for [commands of your own](#commands-of-your-own):

```scala mdoc:compile-only
import laserdisc.redis_8_10.*

val keys = OneOrMoreKeys.unsafeFrom(List(Key("a")))

val value: Protocol[Option[String]] =
  eval[OrNullBulk[Bulk], Option[String]]("return redis.call('GET', KEYS[1])", keys).whenRESP3[OrNull[Bulk]]
```

Without keys, use `evalargs`, `evalshaargs` or `fcallargs`.

## Transactions

`multi` runs commands as a transaction, with nobody else's commands in between.
You send it like any other command:

```scala mdoc:compile-only
import cats.effect.IO

import laserdisc.redis_8_10.*

def setAndIncrement(client: RedisClient[IO]): IO[Maybe[Option[(Maybe[OK], Maybe[Long])]]] =
  client.send(multi(set("a", 1), incr[Long]("a")))
```

The result is:

- `Right(Some(...))`, with one result per command. Each is a `Right`, or a
  `Left` with its error: a failed command doesn't stop or undo the others.
- `Right(None)` when nothing ran because a watched key changed.
- `Left` when the server refused a command, such as one it doesn't know.
  Nothing ran.

To run a transaction only if the values you read are unchanged, send `watch`
with their keys before reading them. If one changes before the transaction
runs, you get `None`: read them again and retry.

A watch is for the whole connection, which the client shares. Other commands
sent on the same client can cancel it, so give code that watches a client of its
own.

If you don't send the transaction after all, send `unwatch`. Otherwise the next
transaction on that client can get `None`, or fail with `WatchLost`.

If the connection closes between `watch` and `multi`, the watch is lost, and
`multi` fails with `WatchLost` without running anything: watch, read and retry.

## The version of your server

Each server and version has its own import, with only what that server has:

```scala mdoc:compile-only
import laserdisc.valkey_8_1.*

val setIfOne = set("a", 2, stringtypes.ifEq(1))
```

A command or option your server doesn't have doesn't compile. `stringtypes.ifEq`,
for example, came in Valkey 8.1 and Redis 8.4, so the same line doesn't compile
with `laserdisc.redis_8_2.*`.

| Server | Import |
| --- | --- |
| Redis 6.2 to 8.10 | `laserdisc.redis_6_2.*`, `laserdisc.redis_7_0.*`, `laserdisc.redis_7_2.*`, `laserdisc.redis_7_4.*`, `laserdisc.redis_8_0.*`, `laserdisc.redis_8_2.*`, `laserdisc.redis_8_4.*`, `laserdisc.redis_8_6.*`, `laserdisc.redis_8_8.*`, `laserdisc.redis_8_10.*` |
| Valkey 7.2 to 9.1 | `laserdisc.valkey_7_2.*`, `laserdisc.valkey_8_0.*`, `laserdisc.valkey_8_1.*`, `laserdisc.valkey_9_0.*`, `laserdisc.valkey_9_1.*` |
| Dragonfly 2.0 | `laserdisc.dragonfly_2_0.*` |
| KeyDB | `laserdisc.redis_6_2.*` |

Each import matches the latest patch release of its version. `HOTKEYS HELP` in
`laserdisc.redis_8_6.*`, for example, needs Redis 8.6.1 or later.

For KeyDB, use `laserdisc.redis_6_2.*`. It doesn't have `LOLWUT`. Send KeyDB's
own commands as [commands of your own](#commands-of-your-own).

An import works with later versions of its server too, so use the one for the
oldest version you run. When you upgrade, upgrade the servers first, then the
import: a later import may send commands an older server doesn't have, or fail
to read its replies.

Redis 7.0 replaced `STRALGO` with `LCS`, so `stralgolcs`, `stralgolcslen` and
`stralgolcsidx` fail on Redis 7.0 and later. Once all your servers run 7.0 or
later, switch to `laserdisc.redis_7_0.*`, and use `lcs`, `lcslen` and `lcsidx`.
They compare the values at two keys, so store values at keys first.

## Dragonfly

`laserdisc.dragonfly_2_0.*` has only what Dragonfly accepts, which leaves out
`MIGRATE`, `OBJECT`, `SWAPDB`, `FUNCTION` and most of `CLUSTER`, for example. It
adds Dragonfly's own commands: `prepend`, `saddex`, `fieldexpire`, `fieldttl`,
`stick`, `clthrottle`, `rm` and `repltakeover`.

Its `ACL SETUSER` rules don't have `reset`, `hashedPassword` or
`removeHashedPassword`. `shutdown` takes `now` or `force` only on their own.

Other differences from Redis:

- `CLUSTER` needs Dragonfly in cluster mode, with `--cluster_mode=emulated` or
  `--cluster_mode=yes`. So do `PUBSUB SHARDCHANNELS` and `PUBSUB SHARDNUMSUB`.
- `role` gives Dragonfly's own type.
- `SORT` ignores `BY`, and its `GET` gives an empty value for a missing key.
- `INFO` with `default` or `everything` gives nothing: use `info` with no
  section, or `all`.
- `ACL LOAD`, `ACL SAVE` and `CONFIG REWRITE` need Dragonfly started with those
  files.
- `client.tracking`, `cached` and `notCached` need
  [RESP3](subscribing.md#knowing-when-keys-change).

## Commands LaserDisc doesn't send

These commands aren't available, on purpose:

| Command | Why |
| --- | --- |
| `PSYNC`, `SYNC`, `REPLCONF` | They're for replicas |
| `ASKING` | The client sends it when a cluster says `ASK` |
| `RESTORE-ASKING`, `CLUSTER SYNCSLOTS`, `XIDMPRECORD` | Servers send these to each other |
| `SCRIPT DEBUG` | It takes over the connection |
| `UNSUBSCRIBE`, `PUNSUBSCRIBE`, `SUNSUBSCRIBE` | Close a [subscription](subscribing.md) instead |
| `HELLO 3` | [Open the client](client.md#resp2-and-resp3) with RESP3 instead |
| `AUTH`, `SELECT`, `HELLO` with `AUTH` | Pass `credentials` and `database` when you [connect](client.md#logging-in-and-choosing-a-database) |
| `QUIT` | Close the client instead |
| `DISCARD` | A transaction is sent whole, so there's never one to cancel |
| `RESET` | It would log out and change the database for everyone on the connection |
| `CLIENT REPLY` | A missing reply breaks the connection |
| Dragonfly's `SHRINK`, `ADDREPLICAOF` | They aren't documented |
| `DEBUG`, `PFDEBUG` | They can crash or stall a server |
