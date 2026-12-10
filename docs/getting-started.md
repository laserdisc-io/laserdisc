# Getting started

## Add LaserDisc to your build

Add the client. On the JVM:

```scala
libraryDependencies += "io.laserdisc" %% "laserdisc-fs2" % "@VERSION@"
```

On Scala.js or Scala Native, use `%%%` instead of `%%`.

For the commands alone, as to write your own client, add `laserdisc-core`
instead. The other modules are on the [home page](index.md). A version's
import, like `laserdisc.redis_8_10`, comes with the client, so make your own
from its commands, its replies and the rest of what it gives:

```scala mdoc:compile-only
object redis_8_10 extends laserdisc.Redis8_10 with laserdisc.Replies8_10 with laserdisc.CoreExports
```

Each version's import in the [API
documentation](https://javadoc.io/doc/io.laserdisc/laserdisc-fs2_3/latest/index.html)
shows what it's made of.

The examples use `*` imports, such as `import laserdisc.redis_8_10.*`. On Scala 2, add
`scalacOptions += "-Xsource:3"`, or write `_` instead. On Scala 2.12, also add
`"-Ypartial-unification"`.

## Run a server

If you don't have one, start Redis with Docker:

```sh
docker run --rm -p 6379:6379 redis
```

## Connect and send commands

```scala mdoc:compile-only
import cats.effect.{IO, IOApp}
import log.effect.{LogLevels, LogWriter}
import log.effect.fs2.SyncLogWriter

import laserdisc.redis_8_10.*

object Main extends IOApp.Simple {
  // logs the client's connections to the console: leave it out to log nothing
  implicit val logWriter: LogWriter[IO] = SyncLogWriter.consoleLogUpToLevel(LogLevels.Info)

  override val run: IO[Unit] =
    RedisClient[IO].to("localhost", 6379).use { client =>
      // both commands go to the server together, and each reply comes back as a Right, or a Left if that command failed
      client.send(set("a", 23), get[PosInt]("a")).flatMap {
        // get gives None when the key doesn't exist, and .value turns the PosInt back into an Int
        case (Right(OK), Right(Some(a))) => IO.println(s"a is ${a.value}")
        case other                       => IO.raiseError(new RuntimeException(s"unexpected reply: $other"))
      }
    }
}
```

`import laserdisc.redis_8_10.*` gives the commands of Redis 8.10, and
everything else you need with them:

- the client, `RedisClient`, and the subscriber, `RedisSubscriber`;
- the types of arguments and replies, such as `Key` and `PosInt`;
- literals as arguments, checked when your code compiles, such as `"a"` as a
  `Key` and `6379` as a `Port`.

Import your server's version, or the oldest one you run: see
[The version of your server](commands.md#the-version-of-your-server). On Scala
2, don't also import `laserdisc.*` or `laserdisc.fs2.*`:
names imported twice don't compile.

`LogWriter` comes from [log-effect](https://github.com/laserdisc-io/log-effect):
see [Logging](client.md#logging).

## Versioning

Versions within a series, such as `0.8.0` and `0.8.1`, are binary compatible:
code built against one runs with the other. Moving to another series, such as
`0.9.0`, may need changes to your code.

## Next steps

- [Commands](commands.md): building commands and reading their replies.
- [Client](client.md): connecting, sending commands and handling errors.
- [Subscribing](subscribing.md): channels, and knowing when keys change.
- [JSON with circe](circe.md): storing JSON.
- [Command line](cli.md): sending commands from a prompt.
- [Platform notes](platform-notes.md): what differs between Scala versions and
  platforms.
- [Upgrading from 0.7](migrating.md): what to change in your code.
