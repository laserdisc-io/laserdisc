# Platform notes

The API is the same on every Scala version and platform, except for the
following.

## Scala 2 and Scala 3

Types such as `Key` and `PosInt` come from
[refined](https://github.com/fthomas/refined) on Scala 2, and from
[Iron](https://github.com/Iltotore/iron) on Scala 3. `from`, `unsafeFrom` and
`.value` work on both. Write types of your own like these with refined on Scala
2, and with Iron on Scala 3.

The examples use `*` imports, such as `import laserdisc.*`. On Scala 2, add
`scalacOptions += "-Xsource:3"`, or write `_` instead. On Scala 2.12, also add
`"-Ypartial-unification"`.

On Scala 2.12, add `"-Yrangepos"` too, so that the error for a command that
needs [RESP3](client.md#resp2-and-resp3) shows the command.

## Scala.js and Scala Native

`laserdisc-core`, `laserdisc-circe`, `laserdisc-fs2` and `laserdisc-cli` work on
the JVM, Scala.js and Scala Native.

On Scala.js, `laserdisc-fs2` and `laserdisc-cli` run on Node.js, not in
browsers.

On Scala Native, TLS needs [s2n-tls](https://github.com/aws/s2n-tls) installed
where your program is built and where it runs. `laserdisc-cli` always needs it.
A server certificate that fails a check takes 10 to 30 seconds to fail, and
commands sent meanwhile wait, and may time out.

On Node.js 26, a connection can stop receiving replies when several come at
once. The commands waiting time out, and the client reconnects. A subscription
fails with `ServerNotResponding`. Node.js 25 and earlier are fine.
