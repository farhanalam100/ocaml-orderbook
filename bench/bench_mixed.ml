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

let dummy : Types.order = { id = 0; side = Types.Buy; price = 0; qty = 0 }

let () =
  Random.init 11;
  let ov = Array.init 100_000 (fun _ -> let s = now () in ns s (now ())) in
  report "timer" ov;
  let book = ref (Book.empty ()) in
  let live = Array.make n dummy in
  let nlive = ref 0 in
  let sub_lat = Array.make n 0 and nsub = ref 0 in
  let can_lat = Array.make n 0 and ncan = ref 0 in
  let missed = ref 0 in
  let mid = ref 1000 and next_id = ref 0 in
  (* pick a random order that is still resting (qty > 0), dropping filled ones *)
  let rec pick () =
    if !nlive = 0 then None
    else begin
      let idx = Random.int !nlive in
      let o = live.(idx) in
      live.(idx) <- live.(!nlive - 1);
      decr nlive;
      if o.Types.qty > 0 then Some o else pick ()
    end
  in
  let t0 = now () in
  for _ = 1 to n do
    mid := !mid + Random.int 3 - 1;
    if Random.int 5 = 0 then begin
      match pick () with
      | None -> ()
      | Some o ->
        let s = now () in
        let b, ok =
          Book.cancel !book ~side:o.Types.side ~price:o.Types.price ~id:o.Types.id
        in
        can_lat.(!ncan) <- ns s (now ());
        incr ncan;
        if not ok then incr missed;
        book := b
    end else begin
      incr next_id;
      let side = if Random.bool () then Types.Buy else Types.Sell in
      let price = if Random.int 8 = 0 then !mid + Random.int 41 - 20 else (match side with Types.Buy -> !mid - 1 - Random.int 20 | Types.Sell -> !mid + 1 + Random.int 20) in
      let o : Types.order =
        { id = !next_id; side; price; qty = 1 + Random.int 100 } in
      let s = now () in
      let b, _ = Book.submit !book o in
      sub_lat.(!nsub) <- ns s (now ());
      incr nsub;
      book := b;
      if o.Types.qty > 0 then begin
        live.(!nlive) <- o;
        incr nlive
      end
    end
  done;
  let total_s = float_of_int (ns t0 (now ())) /. 1e9 in
  let depth levels =
    Book.Prices.fold (fun _ q a -> Queue.fold (fun c (o : Types.order) -> if o.Types.qty > 0 then c + 1 else c) a q) levels 0 in
  Printf.printf "ops/sec: %.0f   resting orders at end: %d   failed cancels (should be 0): %d\n"
    (float_of_int (!nsub + !ncan) /. total_s)
    (depth !book.Book.bids + depth !book.Book.asks)
    !missed;
  report "submit" (Array.sub sub_lat 0 !nsub);
  report "cancel" (Array.sub can_lat 0 !ncan)
