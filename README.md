# LaserDisc

[![Continuous Integration](https://github.com/laserdisc-io/laserdisc/actions/workflows/ci.yml/badge.svg)](https://github.com/laserdisc-io/laserdisc/actions/workflows/ci.yml)
[![Known Vulnerabilities](https://snyk.io/test/github/laserdisc-io/laserdisc/badge.svg?targetFile=build.sbt)](https://snyk.io/test/github/laserdisc-io/laserdisc?targetFile=build.sbt)
[![Maven Central](https://img.shields.io/maven-central/v/io.laserdisc/laserdisc-fs2_3)](https://central.sonatype.com/artifact/io.laserdisc/laserdisc-fs2_3)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
[![Scala Steward badge](https://img.shields.io/badge/Scala_Steward-helping-blue.svg?style=flat&logo=data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAA4AAAAQCAMAAAARSr4IAAAAVFBMVEUAAACHjojlOy5NWlrKzcYRKjGFjIbp293YycuLa3pYY2LSqql4f3pCUFTgSjNodYRmcXUsPD/NTTbjRS+2jomhgnzNc223cGvZS0HaSD0XLjbaSjElhIr+AAAAAXRSTlMAQObYZgAAAHlJREFUCNdNyosOwyAIhWHAQS1Vt7a77/3fcxxdmv0xwmckutAR1nkm4ggbyEcg/wWmlGLDAA3oL50xi6fk5ffZ3E2E3QfZDCcCN2YtbEWZt+Drc6u6rlqv7Uk0LdKqqr5rk2UCRXOk0vmQKGfc94nOJyQjouF9H/wCc9gECEYfONoAAAAASUVORK5CYII=)](https://scala-steward.org)

[![laserdisc-core Scala version support on the JVM](https://index.scala-lang.org/laserdisc-io/laserdisc/laserdisc-core/latest-by-scala-version.svg?platform=jvm)](https://index.scala-lang.org/laserdisc-io/laserdisc/laserdisc-core)
[![laserdisc-core Scala version support on Scala.js](https://index.scala-lang.org/laserdisc-io/laserdisc/laserdisc-core/latest-by-scala-version.svg?platform=sjs1)](https://index.scala-lang.org/laserdisc-io/laserdisc/laserdisc-core)
[![laserdisc-core Scala version support on Scala Native](https://index.scala-lang.org/laserdisc-io/laserdisc/laserdisc-core/latest-by-scala-version.svg?platform=native0.5)](https://index.scala-lang.org/laserdisc-io/laserdisc/laserdisc-core)

LaserDisc is a Scala client for [Redis](https://redis.io/) and for servers that
speak the same protocol, such as [Valkey](https://valkey.io/),
[KeyDB](https://docs.keydb.dev/) and [Dragonfly](https://www.dragonflydb.io/).

Arguments only accept valid values, so a key can't be empty and a port can't be
out of range, and literals are checked when your code compiles. You choose the
type each reply is read as.

LaserDisc works with Scala 2.12, 2.13 and 3.9 or newer, and on the JVM with Java
17 or newer.

| Module | What it gives you | JVM | Scala.js | Scala Native |
| --- | --- | --- | --- | --- |
| `laserdisc-core` | The commands and their replies | ✓ | ✓ | ✓ |
| `laserdisc-fs2` | A client built on [fs2](https://fs2.io/) and [Cats Effect](https://typelevel.org/cats-effect/) | ✓ | ✓ | ✓ |
| `laserdisc-circe` | Store and read values as JSON with [circe](https://circe.github.io/circe/) | ✓ | ✓ | ✓ |
| `laserdisc-cli` | A prompt, like `redis-cli` | ✓ | ✓ | ✓ |

## Usage

Add the client to your build, with the version in the Maven Central badge above
in place of `latestVersion`. On the JVM:

```scala
libraryDependencies += "io.laserdisc" %% "laserdisc-fs2" % latestVersion
```

On Scala.js or Scala Native, use `%%%` instead of `%%`. On Scala 2, add
`scalacOptions += "-Xsource:3"` for the `*` imports, or write `_` instead. On
Scala 2.12, also add `"-Ypartial-unification"`.

With Redis running on `localhost:6379`:

<!-- the same example as docs/index.md, where it's compiled: keep the two the same -->
```scala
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

## Documentation

See [www.laserdisc.io](https://www.laserdisc.io/).

The API documentation lists every command and type:
[laserdisc-core](https://javadoc.io/doc/io.laserdisc/laserdisc-core_3/latest/index.html)
for the commands, and
[laserdisc-fs2](https://javadoc.io/doc/io.laserdisc/laserdisc-fs2_3/latest/index.html)
for the client.

## Versioning

Versions within a series, such as `0.8.0` and `0.8.1`, are binary compatible.
Moving to another series, such as `0.9.0`, may need changes to your code.

## Building

To build LaserDisc or run its tests, see
[Contributing](https://www.laserdisc.io/contributing.html).

## License

LaserDisc is released under the [MIT License](LICENSE).
