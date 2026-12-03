# Contributing

## Running the tests

To run the tests for every Scala version and platform:

```sh
sbt +test
```

These don't need a server.

## Integration tests

The integration tests need real servers. Start them with Docker, at the
versions CI uses:

```sh
docker run -p 6379:6379 -d redis:8.10.3-alpine
docker run -p 6380:6379 -d eqalpha/keydb@sha256:6537505c42355ca1f571276bddf83f5b750f760f07b2a185a676481791e388ac
docker run -p 6381:6379 -d valkey/valkey:9.1.3-alpine
docker run -p 6382:6379 --ulimit memlock=-1 -d docker.dragonflydb.io/dragonflydb/dragonfly:v2.0.2
docker run -p 6383:6383 --ulimit memlock=-1 -d docker.dragonflydb.io/dragonflydb/dragonfly:v2.0.2 --port 6383 --cluster_mode=emulated --cluster_announce_ip=127.0.0.1
```

The KeyDB is 6.3.4, given by digest as its tags each cover one processor type.

The TLS tests need a Redis with TLS only, on port 6390, with the certificates in
`test-setup/tls`. From the repository's root:

```sh
docker run -p 6390:6379 -v "$PWD/test-setup/tls:/tls:ro" -d redis:8.10.3-alpine --port 0 --tls-port 6379 --tls-cert-file /tls/server.crt --tls-key-file /tls/server.key --tls-ca-cert-file /tls/ca.crt --tls-auth-clients no
```

On Scala Native, they need s2n-tls installed, as with `brew install s2n`.

Some tests also need clusters of each server: copy the commands of the
"Start up a Redis cluster" and "Start up a Redis cluster of three primaries"
steps, and the like, in `.github/workflows/ci.yml`.

Then run them for every Scala version and platform:

```sh
sbt +integration/test +integrationJS/test +integrationNative/test
```

### One server version

CI also tests each import against its own server version. To do this for one
import:

```sh
test-setup/matrix.sh redis_7_4
```

It starts the servers in containers, runs the tests and removes the containers.
To keep clear of servers you already run, move its ports:

```sh
LASERDISC_PORT_OFFSET=40000 test-setup/matrix.sh valkey_9_0
```

## Coverage

Each published module needs 90% of statements and 80% of branches covered by
its own tests. Run them in this order, as tests also count towards the modules
they depend on:

```sh
sbt clean coverage \
  core/test core/coverageReport \
  circe/test circe/coverageReport \
  fs2/test fs2/coverageReport \
  cli/test cli/coverageReport \
  laws/test integration/test laserdiscJVM/coverageAggregate
```

This needs the servers too. Each module's report is in its
`target/scala-2.13/scoverage-report/index.html`, and the overall one in
`.jvm/target/scala-2.13/scoverage-report/index.html`.

## Formatting and license headers

```sh
sbt scalafmtAll integration/scalafmtAll scalafmtSbt headerCreateAll
```

`headerCreateAll` adds the license header every source file needs. To check
without changing files, as CI does, use `scalafmtCheckAll`,
`integration/scalafmtCheckAll`, `scalafmtSbtCheck` and `headerCheckAll`.

## The site

The site is built from `docs`. To preview it:

```sh
sbt ++3.9.0 docs/tlSitePreview
```

Then open [http://localhost:4242](http://localhost:4242).
