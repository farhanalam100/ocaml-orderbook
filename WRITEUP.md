# Making cancel 10x faster at the tail

I built a price-time priority matching engine in OCaml (limit and market orders, partial fills, cancels). This note covers the one optimisation that mattered and what went wrong along the way.

## A benchmark I didn't trust

My first benchmarks said everything was fast: millions of orders per second and a median of tens of nanoseconds. Two flaws. The cancel test often picked orders that had already traded, which fail instantly. And orders were placed so close to the mid price that almost everything traded at once, leaving only about 50 orders resting, so every cancel scanned a queue of one. I rewrote it: most orders are passive and rest away from the mid price (about 4,200 resting at the end), cancels target only orders still resting, and the benchmark counts failed cancels, which must be zero.

## The problem

With a realistic book, cancel was about 5x slower than submit at the median and far worse in the tail: p99.9 was 8.6-11.7 us against 375 ns for submit. Cancel scanned every order at its price level.

## The change

I added a hash table from order id to the resting order. Cancel looks the order up and marks it dead (quantity 0), and the matcher skips dead orders when they reach the front of a queue, because a queue cannot cheaply remove from the middle. Two invariants keep this correct: the front of every queue is a live order, and no price level is empty.

| | cancel p50 / p99 / p99.9 | submit p50 / p99 / p99.9 | throughput |
|---|---|---|---|
| before | 459 / 1,250 / 8,600-11,700 ns | 83 / 209-250 / 375 ns | about 3.05M ops/s |
| after | 166 / 416 / 875-1,000 ns | 125 / 417 / 750 ns | about 3.4M ops/s |

Measured on an Apple M5 with 16 GB RAM and a clock that ticks about every 42 ns. The trade-off is real: submit got slower, because each resting order is also inserted into the hash table, and a cancelled order keeps its memory until it reaches the front of its queue. Overall throughput still rose about 11%.

## Changing the internals safely

A randomised test feeds 5,000 random orders and cancels to the book and to a deliberately simple reference matcher. After every step it checks identical trades, an uncrossed book, no empty price levels and equal resting quantity. This let me rewrite cancel, and then make the book explicitly mutable, without worrying that a subtle bug would slip through: any mistake shows up as a failure.

## A hypothesis that failed

Maximum latencies were about 0.3-0.7 ms in every run, and I suspected garbage collection. I added diagnostics: the position of the slowest operation, a count of operations over 100 us, and GC counters. In the default configuration 24 of 160,449 submits (0.015%) were slow, spread across the run, alongside 39 minor and 9 major collections. Giving the minor heap 32 MB cut collections to 4 minor and 3 major and slow submits to 2, but each pause grew to about 3.7 ms and p99.9 submit latency got worse, from 708 to 2,416 ns. I kept the default. I haven't proven GC is the cause with a profiler, and my guess for why the larger heap hurt (it no longer fits in the CPU cache) is untested.

## What I would do next

Allocate less per operation, for example an array-based price ladder instead of a Map, then add a journal so the book can be rebuilt by replaying the log.
