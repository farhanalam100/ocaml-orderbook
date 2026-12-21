open Orderbook

let n = 200_000
let now () = Mtime_clock.now_ns ()
let ns a b = Int64.to_int (Int64.sub b a)

let report name lat =
  let m = Array.length lat in
  Array.sort compare lat;
  let pct p = lat.(min (m - 1) (int_of_float (p *. float_of_int m))) in
  Printf.printf "%-8s n=%-7d p50 %6d ns  p99 %7d ns  p99.9 %8d ns  max %9d ns\n"
    name m (pct 0.50) (pct 0.99) (pct 0.999) lat.(m - 1)

let () =
  Random.init 11;
  let ov = Array.init 100_000 (fun _ -> let s = now () in ns s (now ())) in
  report "timer" ov;
  let book = ref Book.empty in
  let live = Array.make n (0, Types.Buy, 0) in
  let nlive = ref 0 in
  let sub_lat = Array.make n 0 and nsub = ref 0 in
  let can_lat = Array.make n 0 and ncan = ref 0 in
  let mid = ref 1000 and next_id = ref 0 in
  let t0 = now () in
  for _ = 1 to n do
    mid := !mid + Random.int 3 - 1;
    if Random.int 5 = 0 && !nlive > 0 then begin
      let idx = Random.int !nlive in
      let id, side, price = live.(idx) in
      live.(idx) <- live.(!nlive - 1);
      decr nlive;
      let s = now () in
      let b, _ = Book.cancel !book ~side ~price ~id in
      can_lat.(!ncan) <- ns s (now ());
      incr ncan;
      book := b
    end else begin
      incr next_id;
      let side = if Random.bool () then Types.Buy else Types.Sell in
      let price = !mid + Random.int 41 - 20 in
      let o : Types.order =
        { id = !next_id; side; price; qty = 1 + Random.int 100 } in
      let s = now () in
      let b, _ = Book.submit !book o in
      sub_lat.(!nsub) <- ns s (now ());
      incr nsub;
      book := b;
      if o.qty > 0 then begin
        live.(!nlive) <- (o.id, side, price);
        incr nlive
      end
    end
  done;
  let total_s = float_of_int (ns t0 (now ())) /. 1e9 in
  let depth levels =
    Book.Prices.fold (fun _ q a -> a + Queue.length q) levels 0 in
  Printf.printf "ops/sec: %.0f   resting orders at end: %d\n"
    (float_of_int n /. total_s)
    (depth !book.Book.bids + depth !book.Book.asks);
  report "submit" (Array.sub sub_lat 0 !nsub);
  report "cancel" (Array.sub can_lat 0 !ncan)
