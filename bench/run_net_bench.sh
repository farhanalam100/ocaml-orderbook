#!/bin/sh
# Network benchmark for orderbook-server. Starts and stops its own server (on
# port 7790) for every run. Run it from anywhere:  sh bench/run_net_bench.sh
#   A  one client, one order at a time        (cost of a sync per order, over TCP)
#   B  8 clients, 64 orders in flight each    (three runs; group commit across clients)
#   C  like B but with fsync off              (what is left when the disk is out of the picture)
cd "$(dirname "$0")/.." || exit 1
[ -n "$SKIP_BUILD" ] || dune build --release 2>&1 | head -5
SRV=./_build/default/bin/server_main.exe
GEN=${GEN:-./_build/default/bench/loadgen.exe}
PORT=7790
JOURNAL=/tmp/netbench.journal
ERR=/tmp/netbench.err

echo "machine: $(sysctl -n machdep.cpu.brand_string 2>/dev/null || echo unknown), $(( $(sysctl -n hw.memsize 2>/dev/null || echo 0) / 1073741824 )) GB RAM"

run() {
  label=$1; flags=$2; shift 2
  rm -f "$JOURNAL" "$ERR"
  $SRV --journal "$JOURNAL" --port $PORT $flags 2> "$ERR" &
  PID=$!
  i=0
  while ! grep -q listening "$ERR" 2>/dev/null && [ $i -lt 50 ]; do sleep 0.1; i=$((i + 1)); done
  echo
  echo "=== $label"
  $GEN --port $PORT "$@"
  kill -TERM $PID 2>/dev/null
  wait $PID 2>/dev/null
  grep "shutting down" "$ERR" || echo "(server printed no summary)"
}

run "A: 1 client, 1 order in flight, fsync on" "" --clients 1 --orders 5000 --window 1
run "B1: 8 clients, window 64, fsync on" "" --clients 8 --orders 20000 --window 64
run "B2: 8 clients, window 64, fsync on" "" --clients 8 --orders 20000 --window 64
run "B3: 8 clients, window 64, fsync on" "" --clients 8 --orders 20000 --window 64
run "C: 8 clients, window 64, fsync OFF" "--no-sync" --clients 8 --orders 20000 --window 64
rm -f "$JOURNAL" "$ERR"
echo
echo "done. Screenshot everything above and send it."
