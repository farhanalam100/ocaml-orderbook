# ocaml-orderbook

[![CI](https://github.com/farhanalam100/ocaml-orderbook/actions/workflows/ci.yml/badge.svg)](https://github.com/farhanalam100/ocaml-orderbook/actions/workflows/ci.yml)

A price-time priority limit order book and matching engine in OCaml, with tests and latency benchmarks.

Orders match by best price first, then by arrival time. It handles limit orders, market orders, partial fills and cancels for a single instrument, and is tested against a simple reference matcher. See [WRITEUP.md](WRITEUP.md) for the performance case study.

## Quick start

    opam install dune mtime
    dune build
    dune test
    dune exec orderbook -- examples/demo.txt

The program reads one command per line, and `#` starts a comment. With no file argument it reads stdin:

    LIMIT <id> <BUY|SELL> <price> <qty>
    MARKET <id> <BUY|SELL> <qty>
    CANCEL <id>

Output is one `TRADE` line per fill, a result line per `CANCEL`, and the best bid and ask at the end. Order ids must be unique; bad lines are reported with their line number and skipped.

Example: Asha and Bilal each sell 5 at 100, then Chen buys 7 at up to 101. Chen gets 5 from Asha (she was first) and 2 from Bilal, both at the resting price of 100.

    $ dune exec orderbook -- examples/demo.txt
    TRADE maker=1 taker=3 price=100 qty=5
    TRADE maker=2 taker=3 price=100 qty=2
    CANCEL 4 ok
    CANCEL 99 unknown
    TRADE maker=2 taker=5 price=100 qty=2
    best bid: none
    best ask: 100 x 1

## How it works

- Each side of the book is a `Map` from price (integer ticks) to a FIFO `Queue` of orders. A hash table maps order id to the resting order.
- A new order matches against the best opposite price while it crosses. Trades execute at the resting (maker) order's price. Unfilled quantity rests in the book; market orders drop it.
- Cancel looks the order up by id and marks it dead (`qty = 0`). Dead orders are skipped lazily when they reach the front of a queue.
- Contract: a book is single-threaded and mutable. It owns the orders passed to `submit` (it reduces their `qty`), so callers must not reuse them. Invariants: the front of every queue is a live order, and no price level is empty.

## Testing

`dune test` runs unit, randomised and property-based checks:

- Unit tests for partial fills, sweeps across price levels with time priority, non-crossing orders, leftover quantity, cancels and market orders.
- A randomised test: 5,000 random orders and cancels go to the book and to a deliberately simple reference matcher. After every step it checks that the trades are identical, the book is never crossed, no empty price level remains, and the resting quantity matches the reference.

The reference matcher is what made the optimisations below safe to attempt.

### Property-based tests (QCheck)

`test/test_qcheck.ml` generates thousands of random command sequences (limit, IOC, FOK and cancel orders) and checks three properties on each:

1. The book agrees with the reference matcher on every trade and every cancel result, and keeps all its invariants after every step (never crossed, no empty price level, no cancelled order at the front of a queue, resting quantity equal to the reference).
2. IOC and FOK orders never rest, quantity is conserved, and a FOK is filled completely or not at all.
3. Every order's trades respect its limit price and price-time priority.

When a property fails, QCheck shrinks the sequence to a minimal counterexample. I checked this by injecting a bug on purpose (a FOK liquidity check that ignored the limit price): it was reduced to a handful of commands: a few resting sell orders followed by a FOK buy.

## Benchmarks

Machine: Apple M5, 16 GB RAM, macOS. OCaml 5.4.1, `dune exec --release bench/bench_mixed.exe`. Clock resolution is about 42 ns, so one-tick differences are not meaningful.

Workload: 200,000 operations, 20% cancels (only of orders still resting), mostly passive orders within 20 ticks of a drifting mid price, about 4,200 resting orders at the end. Ranges are over repeated runs.

| Version | submit p50 / p99 / p99.9 | cancel p50 / p99 / p99.9 | Throughput |
|---|---|---|---|
| Baseline: cancel scans the price level | 83 / 209-250 / 375 ns | 459 / 1,250 / 8,600-11,700 ns | about 3.05M ops/s |
| Order-id index + lazy deletion | 125 / 417 / 750 ns | 166 / 416-417 / 875-1,000 ns | about 3.4M ops/s |
| Explicitly mutable book (current) | 125 / 416-417 / 708-750 ns | 166 / 375-417 / 710-1,500 ns | 3.45-3.55M ops/s |

The id index cuts cancel tail latency about 10x. Submit gets slower, because each resting order is also inserted into a hash table, but overall throughput rises about 11%. The mutable-book change was made for an honest API, not for speed; latency is unchanged within clock resolution.

An earlier version of the benchmark made cancels look cheap: it cancelled orders that had already traded, and it kept only about 50 orders resting. Both were fixed before the numbers above were taken.

### Tail-latency spikes

Maximum latencies of about 0.3-0.7 ms appear in every run. In the default configuration, 24 of 160,449 submits (0.015%) and 2 of 39,551 cancels took over 100 us, spread across the run rather than at start-up, alongside 39 minor and 9 major GC collections. Giving the minor heap 32 MB (`OCAMLRUNPARAM=s=4M`) cut collections to 4 minor and 3 major and slow submits to 2, but those pauses grew to about 3.7 ms and p99.9 submit latency rose from 708 ns to 2,416 ns, so the default minor heap is kept. The spikes are too rare to affect p99.9. Removing them would need allocating less per operation (for example an array-based price ladder instead of a Map).

## Order types

| Command | Behaviour |
|---|---|
| `LIMIT` | Trades at the limit price or better; any unfilled quantity rests in the book. |
| `MARKET` | Trades at any price; any unfilled quantity is dropped. |
| `IOC` (immediate-or-cancel) | Like `LIMIT`, but the unfilled quantity is cancelled instead of resting (`EXPIRED` in the output). |
| `FOK` (fill-or-kill) | Fills the whole quantity at the limit price or better, or does nothing at all (`KILLED` in the output). The book first checks the available liquidity, ignoring cancelled orders and prices beyond the limit. |

IOC and FOK orders never rest, so their ids cannot be cancelled. See `examples/tif.txt`. The randomised test mixes IOC and FOK orders in with limit orders and checks every result against the reference matcher, and that a FOK is either completely filled or left untouched.

## Limitations

- One instrument, one thread; no persistence, networking or risk checks.
- Prices are positive integer ticks; quantities are positive integers.
- Order ids must be unique (`submit_checked` rejects a duplicate id; plain `submit` assumes uniqueness).
- Cancelled orders behind a live one are freed in batches: the queues are rebuilt once dead orders outnumber live ones (and exceed 1,024), so memory stays bounded and cancel is O(1) amortised, with an occasional O(n) pause.
- Maximum latencies include occasional garbage-collector pauses (see above).

## Roadmap

- ~~Journal every order and recover by replaying the log.~~ Done, see Durability.
- TCP gateway and risk checks.
- Array-based price ladder to cut allocation.

## License

Licensed under either of

- MIT license ([LICENSE-MIT](LICENSE-MIT))
- Apache License, Version 2.0 ([LICENSE-APACHE](LICENSE-APACHE))

at your option.

## Durability: journal and crash recovery

`orderbook --journal exchange.log orders.txt` writes every command to a log **before** applying it, so the book can be rebuilt after a crash:

    orderbook --journal exchange.log orders.txt    # run, logging each command
    orderbook --journal exchange.log --status      # restart: replay the log, show the book

- **Log commands, not results.** Matching is deterministic, so replaying the same commands in the same order rebuilds the same book. The CLI and the replay share one function (`Engine.apply`), so they cannot disagree.
- **Record format:** `seq|payload|checksum`, one per line, with sequence numbers that must be consecutive.
- **Torn writes:** if the process dies mid-write, the unfinished last record is detected (no newline, or bad checksum) and discarded on restart. Damage anywhere else is reported and the journal is not opened for appending.
- **Durability levels:** every record is flushed to the operating system before the command is applied, which survives the process being killed (`kill -9`). By default each record is also `fsync`ed, which is needed to survive power loss (as far as I know macOS needs `F_FULLFSYNC` for a hard guarantee, which this does not use); `--no-sync` skips it for speed.
- **After a crash:** a command that was logged but whose answer never reached the client is still replayed, so a client without an answer must check before retrying (a retry with the same id is rejected as a duplicate).

How it is tested (`test/test_journal.ml`): a 3,000-command mixed workload is replayed and compared with the live book; a journal is cut at **every byte offset** and each cut must recover exactly the complete records before it; damaged records are detected in the middle and at the end of the file; and a reopened journal repairs its tail and continues the sequence. Run `examples/crash_demo.sh` to `kill -9` the program mid-run and recover.


## What durability costs

`bench/bench_journal.ml` runs the same 300,000-command stream (limit, IOC, market and cancel orders) several ways. Measured on Apple M5, 16 GB RAM, release build. Each row is the median of three runs by throughput, with the latencies from that run.

| Mode | Throughput | p50 | p99 | p99.9 |
|---|---|---|---|---|
| No journal | 3.22M ops/s | 167 ns | 458 ns | 1,042 ns |
| Journal, flush each command | 228k ops/s | 4,042 ns | 6,791 ns | 42,083 ns |
| Journal, flush, batch of 256 | 777k ops/s | 302 µs | 433 µs | 5.1 ms |
| Journal, **fsync each command** | 24.8k ops/s | 36.8 µs | 64.8 µs | 84.8 µs |
| Journal, fsync, batch of 16 | 264k ops/s | 54.7 µs | 109 µs | 252 µs |
| Journal, fsync, batch of 128 | 577k ops/s | 205 µs | 431 µs | 1.96 ms |
| Journal, fsync, batch of 1,024 | 720k ops/s | 1.33 ms | 2.95 ms | 10.8 ms |

For batched rows the latency is **per batch**: the time until every command in the batch is durable and its result can be returned. It is not per command.

- **Logging costs about 14x** in throughput (3.22M to 228k ops/s), mostly one write call to the operating system per command.
- **`fsync` on every command costs about another 9x** (228k to 24.8k ops/s).
- **Group commit** (`Store.exec_batch`, `--batch N`) writes a batch, syncs once, then applies and acknowledges. With `fsync` it reaches 577k ops/s at a batch of 128 (23x the per-command `fsync` row) and 720k at 1,024 (29x). A batched `fsync` row beats the unbatched flush-only row because it also removes the per-command write call.
- **The trade-off is waiting.** The time until a command is durable rises from 37 µs (one command per sync) to 205 µs (batch of 128) and 1.3 ms (batch of 1,024). Bigger batches buy throughput with latency. This benchmark feeds commands as fast as it can and does not model arrivals, so it does not show how queueing behaves under a real load.
- **What is left is about 1 µs per command of journal work** (record encoding and checksum) on top of 0.3 µs for the engine itself, at the larger batch sizes. I have not profiled it yet, so I do not claim where the time goes.

Caveats: on macOS, `fsync` does not force the drive's own cache to flush, so a truly power-loss-safe write is probably slower than the `fsync` rows show. Throughput varied between runs by up to about 9% (`fsync` each command: 24.3k to 29.1k ops/s). The 1,024 batch row has only about 290 batches, so its p99.9 is effectively the maximum. The workload is synthetic with a shallow book (prices 95 to 105), on one machine.

Run it with `dune exec --release bench/bench_journal.exe`. To use group commit from the command line: `orderbook --journal exchange.log --batch 128 orders.txt`.

## TCP gateway

`orderbook-server` lets many clients trade over TCP with the same text commands as the command-line program, on top of the journal and group commit.

    dune exec orderbook-server -- --journal exchange.log --port 7777
    nc localhost 7777
    LIMIT 1 SELL 100 5
    ACK 1

Replies, one per line: `ACK <id>` (accepted **and durable**), `TRADE maker=.. taker=.. price=.. qty=..` (sent to both sides), `EXPIRED <id> qty=<n>` (IOC), `KILLED <id>` (FOK), `CANCEL <id> ok|unknown`, `REJECT <id> duplicate`, `BOOK bid=<p>x<q>|none ask=<p>x<q>|none` (answer to `BOOK`), `ERROR <message>`. `QUIT` closes the connection after the replies to earlier commands.

How it works:

- **One thread, one event loop** (`Unix.select`). No locks, and a single deterministic order of commands.
- **Group commit across clients.** Each pass gathers the lines that have arrived from all clients (one line per client per round, so a busy client cannot starve the others, up to `--max-batch`), writes them to the journal with **one sync**, and only then applies each command and replies. Nothing is applied or acknowledged before the sync. Batch size comes from the load: no timers.
- **Replies reflect order.** Replies, and `BOOK`, see exactly the commands before them in the stream.
- **Defensive:** lines over 4 KB are refused, a client that leaves 1 MB of replies unread is dropped, at most 500 connections, a client that stops sending still gets the replies to what it already sent. If the journal cannot be written, the server stops rather than acknowledge anything it could not log.
- **Restart:** the journal rebuilds the book and the set of used ids, so a retried id after a crash is rejected as a duplicate.

Not here yet: **no authentication or TLS**, so any client may cancel any order. The server listens on `127.0.0.1` by default; do not expose it. Resting orders stay when their owner disconnects. Maker notifications are only sent for orders placed in the current run (the journal does not record who owned an order).

Tests (`test/test_server.ml`) use real sockets: trades notify both sides and nobody else, split and pipelined lines, 10 clients sharing one sync, the batch cap with many clients, early close, `QUIT`, oversized lines, and restart recovery. Load test: `dune exec bench/loadgen.exe -- --port 7777 --clients 8 --orders 20000 --window 64` against a running server prints throughput and the latency from sending an order to its durable `ACK`.

## Network gateway performance

Measured on Apple M5, 16 GB RAM with `run_net_bench.sh` (`sh bench/run_net_bench.sh`; it builds with `--release` and starts its own server). Server and load generator ran on the same machine over loopback; every order is a limit order and **an `ACK` means the order is already in the journal**. Latency is measured from sending an order to receiving its `ACK`.

| Run | Clients x in flight | Throughput | Ack p50 | Ack p99 | Commands per sync |
|---|---|---|---|---|---|
| A: one order at a time, `fsync` on | 1 x 1 | 15.2k orders/s | 62 us | 124 us | 1 |
| B: pipelined, `fsync` on (median of 3) | 8 x 64 | 296k orders/s | 1,503 us | 4,295 us | 255 |
| C: as B, `fsync` off (one run) | 8 x 64 | 336k orders/s | 1,294 us | 4,182 us | 254 (flushes) |

The three B runs gave 296k to 303k orders/s.

- **Group commit across clients.** In run B, 160,000 commands needed 628 syncs instead of 160,000, and throughput went from 15.2k to 296k orders/s (19.5x). Batches form from the load: there are no timers and no tuning.
- **Throughput is bought with latency.** The median ack rises from 62 us to about 1.5 ms. That is queueing, not the sync: 8 x 64 = 512 orders are in flight at about 296k orders/s, so each waits about 1.7 ms behind the others (512 / 296,000). A smaller window gives a lower latency.
- **`fsync` is a small part of the cost at this load.** Turning it off (run C) raises throughput by about 13%, because 255 commands share every sync.

Caveats: the load generator is single-threaded and shares the machine with the server, so it may understate what the server alone can do (not measured). Loopback is not a real network. On macOS, `fsync` does not force the drive's own cache to flush, so a truly power-loss-safe sync is probably slower. The orders cross a shallow book (prices 95 to 105). Every run, including the `fsync`-off one, shows the same worst case of about 22 ms (p99.9 is almost equal to the maximum); I suspect a start-up effect but have not investigated, so only p99 is quoted above.
