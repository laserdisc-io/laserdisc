# Client benchmarks

These benchmarks compare laserdisc with other Redis clients for the JVM:
[Lettuce](https://github.com/redis/lettuce),
[Jedis](https://github.com/redis/jedis),
[Valkey GLIDE](https://github.com/valkey-io/valkey-glide),
[redis4cats](https://github.com/profunktor/redis4cats) and
[rediculous](https://github.com/davenverse/rediculous). Each benchmark runs
with every client, over RESP2 and over RESP3. They use
[JMH](https://github.com/openjdk/jmh).

| Benchmark | What it measures |
| --- | --- |
| `RoundTripBench` | How long a single `GET` takes |
| `CallersBench` | `GET`s per second, with 1, 16 or 256 callers sharing one client |
| `BatchBench` | `SET`s per second, sending 100 at a time |
| `ValueBench` | `SET`s and `GET`s per second, with values of 10 B, 1 KiB, 100 KiB and 2 MiB |
| `ReadsBench` | `MGET` of 100 keys, `LRANGE` of 1000 items and `HGETALL` of 1000 fields, per second |
| `PubSubBench` | Messages per second, from publishing to receiving them |
| `ClusterCallersBench` | The same as `CallersBench`, on a cluster |

Each client is set up the way its own documentation suggests. Jedis uses a
pool of connections and a thread per caller. The others share one connection.

## Laserdisc alone

These run without a server, only for laserdisc:

| Benchmark | What it measures |
| --- | --- |
| `HandlerBench` | Sends per second through the client's handler alone, each answered at once |
| `FloorBench` | Sends per second with 1, 16 or 256 callers, through the client's handler and queue to a fiber that answers them, against the same with Cats Effect alone |
| `WireBench` | `GET`s per second with 1, 16 or 256 callers through the whole client, over a socket in memory that answers each command at once |

## Running them

Start Redis on port 6400. For `ClusterCallersBench`, also start a cluster with
a node on port 7400. Then, from the repository's root:

```sh
sbt "fs2-bench/Jmh/run -p client=laserdisc,lettuce -p protocol=3 .*CallersBench.*"
```

The last argument picks the benchmarks by name. `-p` picks the clients, the
protocols, and the number of callers or the value sizes. Leave either out to run
everything.

The benchmarks write their own data, under keys that start with `bench:`, so
don't point them at a server whose data you need.

To use other addresses, add `-jvmArgsAppend` followed by any of
`-Dbench.host=…`, `-Dbench.port=…`, `-Dbench.cluster.host=…` and
`-Dbench.cluster.port=…`.

Some runs fail, as the clients can't do everything:

- GLIDE can only subscribe over RESP3, so `PubSubBench` fails for GLIDE over
  RESP2.
- rediculous only speaks RESP2, so every benchmark fails for it over RESP3.
- rediculous can't read the cluster's slots as Redis 7 and later send them, so
  `ClusterCallersBench` fails for it.

The benchmarks build with Scala 2.13 and 3 only, as rediculous isn't published
for 2.12.
