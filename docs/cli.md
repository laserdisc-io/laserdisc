# Command line

`laserdisc-cli` is a prompt for sending commands to a server, like `redis-cli`.

Start it with the server's host and port. With
[coursier](https://get-coursier.io/):

```sh
cs launch io.laserdisc:laserdisc-cli_3:@VERSION@ -M laserdisc.cli.CLI -- localhost 6379
```

From a checkout of this repository, with sbt:

```sh
sbt "cli/run localhost 6379"
```

On Scala Native, run `cliNative/run` the same way. It needs
[s2n-tls](https://github.com/aws/s2n-tls), as from `brew install s2n`: see
[Platform notes](platform-notes.md). On Scala.js, build it, then start it with
Node.js:

```sh
sbt "++3.9.0" cliJS/fastLinkJS
node cli/js/target/scala-3.9.0/laserdisc-cli-fastopt/main.js localhost 6379
```

## Options

For a password, add `-a` (or `--password`), and `--user` for a user. For a
database other than 0, add `-n` (or `--database`):

```sh
sbt "cli/run localhost 6379 --user app -a secret -n 2"
```

Others on your machine can see a password given with `-a`. To hide it, set
`REDISCLI_AUTH` instead, as with `redis-cli`:

```sh
export REDISCLI_AUTH=secret
sbt "cli/run localhost 6379 --user app -n 2"
```

If the server refuses the password or the database, the prompt says why and
stops.

For TLS, add `--tls`: the server's certificate has to be signed by an authority
your system trusts. For an authority of your own, add `--cacert` and its
certificate's file, in PEM:

```sh
sbt "cli/run redis.internal 6380 --tls --cacert ca.pem"
```

`--insecure` skips checking the certificate. Use it only to try things out.

For a cluster, add `-c` (or `--cluster`): each command goes to the node that
serves its keys, as with `redis-cli -c`. Without it, the prompt shows the
cluster's `MOVED` errors.

`--help` lists the options.

## Sending commands

Type a command and its arguments, and press Enter:

```
localhost:6379> SET greeting "hello world"
<<< OK - [1.20ms]
localhost:6379> GET greeting
<<< "hello world" - [0.48ms]
```

Each reply is shown as `redis-cli` shows it, with how long it took.

Put arguments with spaces in quotes. Double quotes understand escapes such as
`\n` and `\x41`. Single quotes take everything as it is, except `\'`.

Blocking commands, such as `BLPOP`, wait as long as you ask, and with 0, for as
long as it takes:

```
localhost:6379> BLPOP jobs 0
```

To stop waiting, press Ctrl-C. This also leaves the prompt. To leave, press
Ctrl-D.

`MULTI`, `EXEC` and `WATCH` work as with `redis-cli`. If the connection drops
during a transaction, the commands you type next fail with `TransactionLost`,
and aren't sent, until `EXEC` or `DISCARD`.

The prompt refuses these commands:

- `SUBSCRIBE`, `PSUBSCRIBE`, `SSUBSCRIBE` and `MONITOR`: see
  [Subscribing](subscribing.md).
- `UNSUBSCRIBE`, `PUNSUBSCRIBE` and `SUNSUBSCRIBE`.
- `SYNC`, `PSYNC` and `REPLCONF`, which are for replicas.
- `CLIENT REPLY OFF` and `CLIENT REPLY SKIP`.
- `HELLO 3`, unless you started the prompt with `-3`.
- `RESET` and `QUIT`.
- `AUTH`, `HELLO` with `AUTH`, and `SELECT`: use `-a`, `--user` and `-n`
  instead.

## RESP3

To speak [RESP3](client.md#resp2-and-resp3), add `-3` (or `--resp3`). Replies
then come as RESP3 sends them, such as maps and sets.

After `CLIENT TRACKING ON`, the prompt shows when a key you read changes:

```
localhost:6379> CLIENT TRACKING ON
<<< OK - [0.31ms]
localhost:6379> GET greeting
<<< "hello world" - [0.40ms]
localhost:6379>
<<< invalidate: greeting
localhost:6379>
```

`invalidate: everything` means any key you read may have changed.

`CLIENT CACHING YES` or `NO` is sent with the next command you type, as it
applies to that command only. In a transaction, it's sent as you type it.

```
localhost:6379> CLIENT CACHING YES
(sent with the next command)
localhost:6379> GET greeting
<<< "hello world" - [0.42ms]
```
