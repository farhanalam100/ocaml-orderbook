open Orderbook

(* How many words does each operation allocate on the OCaml heap?
   Same workload as bench_mixed, but no clock: only Gc.minor_words around the
   book call. The cost of taking the measurement is calibrated and subtracted. *)

let n = 200_000
let dummy : Types.order = { id = 0; side = Types.Buy; price = 0; qty = 0 }

let () =
  Random.init 11;
  let overhead =
    let acc = ref 0. in
    for _ = 1 to 100_000 do
      let a = Gc.minor_words () in
      let b = Gc.minor_words () in
      acc := !acc +. (b -. a)
    done;
    !acc /. 100_000.
  in
  let book = Book.empty () in
  let live = Array.make n dummy in
  let nlive = ref 0 in
  (* submits that only rest, submits that trade, cancels *)
  let rest_w = ref 0. and rest_n = ref 0 in
  let trade_w = ref 0. and trade_n = ref 0 in
  let can_w = ref 0. and can_n = ref 0 in
  let mid = ref 1000 and next_id = ref 0 in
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
  for _ = 1 to n do
    mid := !mid + Random.int 3 - 1;
    if Random.int 5 = 0 then begin
      match pick () with
      | None -> ()
      | Some o ->
        let a = Gc.minor_words () in
        ignore (Book.cancel book ~id:o.Types.id);
        let b = Gc.minor_words () in
        can_w := !can_w +. (b -. a -. overhead);
        incr can_n
    end else begin
      incr next_id;
      let side = if Random.bool () then Types.Buy else Types.Sell in
      let price =
        if Random.int 8 = 0 then !mid + Random.int 41 - 20
        else
          (match side with
           | Types.Buy -> !mid - 1 - Random.int 20
           | Types.Sell -> !mid + 1 + Random.int 20)
      in
      let o : Types.order =
        { id = !next_id; side; price; qty = 1 + Random.int 100 } in
      let a = Gc.minor_words () in
      let ts = Book.submit book o in
      let b = Gc.minor_words () in
      let w = b -. a -. overhead in
      if ts = [] then (rest_w := !rest_w +. w; incr rest_n)
      else (trade_w := !trade_w +. w; incr trade_n);
      if o.Types.qty > 0 then begin
        live.(!nlive) <- o;
        incr nlive
      end
    end
  done;
  let line name w k =
    if k > 0 then
      Printf.printf "%-28s %7d ops   %6.1f words (%5.0f bytes) per op\n"
        name k (w /. float_of_int k) (8. *. w /. float_of_int k)
  in
  Printf.printf "measurement overhead (subtracted): %.1f words\n" overhead;
  line "submit, no trade (rests)" !rest_w !rest_n;
  line "submit, trades" !trade_w !trade_n;
  line "cancel" !can_w !can_n;
  let all_w = !rest_w +. !trade_w +. !can_w in
  let all_n = !rest_n + !trade_n + !can_n in
  line "all operations" all_w all_n
