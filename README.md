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

Machine: Apple M5, 16 GB RAM, macOS. OCaml 5.4.1, `dune exec --release`. Clock resolution is about 42 ns.
Mixed workload: 200,000 operations, 20% cancels, orders within 20 ticks of a drifting mid price, about 9,000 resting orders at the end.

### Baseline (Map of Queues, cancel scans the price level)

| Operation | p50 | p99 | p99.9 |
|-----------|-----|-----|-------|
| submit | 84 ns | 334 ns | 542 ns |
| cancel | 42 ns | 1,042 ns | 1,833 ns |

Throughput: about 4.0M ops/sec.
