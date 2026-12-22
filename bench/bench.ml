open Orderbook

let n = 200_000
let warmup = 20_000

let now () = Mtime_clock.now_ns ()

let () =
  Random.init 7;
  let orders =
    Array.init (n + warmup) (fun i ->
        let side = if Random.bool () then Types.Buy else Types.Sell in
        ({ id = i + 1; side; price = 95 + Random.int 11; qty = 1 + Random.int 10 }
          : Types.order))
  in
  let book = ref (Book.empty ()) in
  for i = 0 to warmup - 1 do
    book := fst (Book.submit !book orders.(i))
  done;
  let lat = Array.make n 0 in
  let t0 = now () in
  for i = 0 to n - 1 do
    let s = now () in
    book := fst (Book.submit !book orders.(warmup + i));
    lat.(i) <- Int64.to_int (Int64.sub (now ()) s)
  done;
  let total_s = Int64.to_float (Int64.sub (now ()) t0) /. 1e9 in
  Array.sort compare lat;
  let pct p = lat.(min (n - 1) (int_of_float (p *. float_of_int n))) in
  Printf.printf "orders:      %d\n" n;
  Printf.printf "throughput:  %.0f orders/sec\n" (float_of_int n /. total_s);
  Printf.printf "latency p50:   %d ns\n" (pct 0.50);
  Printf.printf "latency p99:   %d ns\n" (pct 0.99);
  Printf.printf "latency p99.9: %d ns\n" (pct 0.999);
  Printf.printf "latency max:   %d ns\n" lat.(n - 1)
