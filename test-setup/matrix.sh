#!/usr/bin/env bash
# Runs the integration tests of one version's import against a server of that version, a cluster of four of its nodes, and a cluster of
# three primaries sharing the slots, in containers
# of their own that are removed afterwards. Set LASERDISC_PORT_OFFSET to move every port, so that it can run next to other servers.
#
#   test-setup/matrix.sh redis_7_4
set -euo pipefail

import="${1:?usage: test-setup/matrix.sh <import>, like redis_7_4 or valkey_9_0}"
offset="${LASERDISC_PORT_OFFSET:-0}"
version="$(echo "${import#*_}" | tr _ .)"

case "$import" in
  redis_*)  image="redis:$version-alpine";         server=redis-server;  cli=redis-cli;  suites=Redis;  variable=LASERDISC_REDIS_IMPORT;  port=6379; first=7100 ;;
  valkey_*) image="valkey/valkey:$version-alpine"; server=valkey-server; cli=valkey-cli; suites=Valkey; variable=LASERDISC_VALKEY_IMPORT; port=6381; first=7120 ;;
  *) echo "$import isn't a Redis or Valkey import" >&2; exit 1 ;;
esac

port=$((port + offset))
first=$((first + offset))
ports="$first $((first + 1)) $((first + 2)) $((first + 3))"
primaries="$((first + 100)) $((first + 101)) $((first + 102))"
name="laserdisc-$import-$offset"

node() { echo "$server --port $1 --cluster-enabled yes --cluster-config-file nodes-$1.conf --protected-mode no"; }
nodes=""
published=""
for p in $ports; do
  published="$published -p $p:$p"
  if [ "$p" = "$((first + 3))" ]; then nodes="$nodes exec $(node "$p")"; else nodes="$nodes $(node "$p") --daemonize yes;"; fi
done

# the three primaries are made a cluster as their container starts
sharded=""
sharded_published=""
ready_primaries=""
for p in $primaries; do
  sharded="$sharded $(node "$p") --daemonize yes;"
  sharded_published="$sharded_published -p $p:$p"
  ready_primaries="$ready_primaries${ready_primaries:+ && }$cli -p $p ping"
done
sharded="$sharded until $ready_primaries; do sleep 0.1; done; $cli --cluster create $(for p in $primaries; do printf '127.0.0.1:%s ' "$p"; done)--cluster-yes; exec tail -f /dev/null"

# only the containers this run started are stopped, by the ids docker gave them, and --rm removes them once stopped: a container of
# another run with the same name is left alone, as this run's docker run fails before it has an id
server_id=""
cluster_id=""
sharded_id=""
stop() { for id in $server_id $cluster_id $sharded_id; do docker stop "$id" >/dev/null 2>&1 || true; done; }
trap stop EXIT
server_id=$(docker run --rm -d --name "$name" -p "$port:6379" "$image")
# shellcheck disable=SC2086
cluster_id=$(docker run --rm -d --name "$name-cluster" $published --entrypoint sh "$image" -c "$nodes")
# shellcheck disable=SC2086
sharded_id=$(docker run --rm -d --name "$name-sharded" $sharded_published --entrypoint sh "$image" -c "$sharded")

for _ in $(seq 1 60); do
  ready=yes
  docker exec "$server_id" "$cli" ping >/dev/null 2>&1 || ready=no
  for p in $ports; do docker exec "$cluster_id" "$cli" -p "$p" ping >/dev/null 2>&1 || ready=no; done
  docker exec "$sharded_id" "$cli" -p "$((first + 100))" cluster info 2>/dev/null | grep -q cluster_state:ok || ready=no
  [ "$ready" = yes ] && break
  sleep 1
done
[ "$ready" = yes ] || { echo "$image didn't start" >&2; exit 1; }

echo "Testing $import against $image"
env "$variable=$import" "LASERDISC_PORT_OFFSET=$offset" sbt "++3.9.0" "integration/testOnly laserdisc.fs2.$suites*"
