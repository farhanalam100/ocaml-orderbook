#!/bin/sh
# Kill the exchange with kill -9 in the middle of a run, then recover from its journal.
set -e
cd "$(dirname "$0")/.."
dune build ./bin/main.exe
BIN=_build/default/bin/main.exe
LOG=/tmp/orderbook-crash-demo.journal
ORDERS=/tmp/orderbook-crash-demo.txt
rm -f "$LOG"

echo "generating 3,000,000 orders..."
python3 - > "$ORDERS" << 'PY'
import random
random.seed(1)
for i in range(1, 3000001):
    side = random.choice(["BUY", "SELL"])
    print(f"LIMIT {i} {side} {95 + random.randint(0, 10)} {random.randint(1, 10)}")
PY

"$BIN" --journal "$LOG" --no-sync "$ORDERS" > /dev/null 2>&1 &
PID=$!

# Wait until the program has really started writing (the first run of a freshly
# built program can be slow to start), then let it run a little longer.
i=0
while [ ! -s "$LOG" ] && [ "$i" -lt 100 ]; do
  sleep 0.1
  i=$((i + 1))
done
if [ ! -s "$LOG" ]; then
  kill -9 "$PID" 2>/dev/null || true
  echo "the program did not start writing a journal within 10 seconds."
  echo "try it by hand:  $BIN --journal $LOG --no-sync $ORDERS"
  exit 1
fi
sleep 0.2

if kill -9 "$PID" 2>/dev/null; then
  echo "process killed with kill -9 mid-run"
else
  echo "the run finished before the kill; use a bigger order file to see a real crash"
fi
wait "$PID" 2>/dev/null || true

echo "journal on disk: $(wc -l < "$LOG" | tr -d ' ') complete records"
echo "recovering from the journal alone:"
"$BIN" --journal "$LOG" --status
