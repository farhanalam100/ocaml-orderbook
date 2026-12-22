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
