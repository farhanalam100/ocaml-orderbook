# ocaml-orderbook

A price-time priority matching engine in OCaml, with tests and latency benchmarks.

## Status
- [x] Limit orders with partial fills
- [x] Cancel and market orders
- [x] Tests: unit tests plus randomised testing against a reference matcher
- [ ] Benchmarks

## Run
    dune exec orderbook
## Benchmarks

Machine: Apple M5, 16 GB RAM, macOS. OCaml 5.4.1, `dune exec --release bench/bench_mixed.exe`. Clock resolution is about 42 ns.
Workload: 200,000 operations, 20% cancels (only of orders still resting), mostly passive orders within 20 ticks of a drifting mid price, about 4,200 resting orders at the end. Ranges are over 3 runs.

### Baseline: Map of Queues, cancel scans the price level

| Operation | p50 | p99 | p99.9 |
|-----------|-----|-----|-------|
| submit | 83 ns | 209-250 ns | 375 ns |
| cancel | 459 ns | 1,250 ns | 8.6-11.7 us |

Throughput: about 3.05M ops/sec.

### Optimisation 1: order-ID index with lazy deletion

Cancel looks the order up in a hash table (id to order) and marks it dead; the matcher skips dead orders at the front of a queue. No price-level scan.

| Operation | Baseline p50 / p99 / p99.9 | After p50 / p99 / p99.9 |
|-----------|----------------------------|-------------------------|
| cancel | 459 ns / 1,250 ns / 8.6-11.7 us | 166 ns / 416 ns / 875-1,000 ns |
| submit | 83 ns / 209-250 ns / 375 ns | 125 ns / 417 ns / 750 ns |

Throughput: about 3.05M to 3.4M ops/sec (3 runs each). Cancel tail latency drops about 10x; submit is slower because each resting order is also inserted into the hash table. All unit tests and the randomised test against the reference matcher pass.

### Design: a mutable book with an explicit contract

- A `Book.t` is single-threaded and mutable. `submit` and `cancel` change it in place; `submit` returns the trades.
- The book owns every order passed to `submit`: it reduces `qty` as the order trades, so callers must not reuse an order record.
- A cancelled order is marked dead (`qty = 0`) and removed lazily. Invariants, checked by the randomised test: the front of every queue is a live order, and no price level is empty.

### Optimisation 2: mutable book (correctness change, not a speed-up)

Latency is unchanged within the clock resolution (submit p50 125 ns, p99 416-417 ns; cancel p50 166 ns, p99 375-417 ns). Throughput is 3.45-3.53M ops/sec over 9 runs, about 2% above the previous version. Maximum latencies are about 665 us for submit and 340-400 us for cancel, probably garbage-collector pauses, which is the next thing to investigate.

### Investigation: tail-latency spikes

Maximum latencies of about 0.3-0.7 ms appear in every run. In the default configuration, 24 of 160,449 submits (0.015%) and 2 of 39,551 cancels took over 100 us, spread across the run rather than at start-up, alongside 39 minor and 9 major GC collections. Giving the minor heap 32 MB (`OCAMLRUNPARAM=s=4M`) cut collections to 4 minor and 3 major and slow submits to 2, but those pauses grew to about 3.7 ms and p99.9 submit latency rose from 708 ns to 2,416 ns, so the default minor heap is kept. The spikes are too rare to affect p99.9. Removing them would need allocating less per operation (for example an array-based price ladder instead of a Map), which is future work.

## Usage

    dune exec orderbook -- examples/demo.txt

Input is one command per line (`#` starts a comment); with no file argument it reads stdin:

    LIMIT <id> <BUY|SELL> <price> <qty>
    MARKET <id> <BUY|SELL> <qty>
    CANCEL <id>

Output is one `TRADE` line per fill, a result line per `CANCEL`, and the best bid and ask at the end. Order ids must be unique; bad lines are reported with their line number and skipped.
