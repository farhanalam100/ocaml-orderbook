open Orderbook

(* Naive reference matcher: a plain list, sorted on every order. *)
type rest = { seq : int; id : int; side : Types.side; price : int; mutable q : int }

let model_submit resting seq id side price qty =
  let trades = ref [] and remaining = ref qty in
  let eligible r =
    r.side <> side && r.q > 0
    && (match side with Types.Buy -> r.price <= price | Types.Sell -> r.price >= price)
  in
  let order a b =
    let pc =
      match side with
      | Types.Buy -> compare a.price b.price
      | Types.Sell -> compare b.price a.price
    in
    if pc <> 0 then pc else compare a.seq b.seq
  in
  List.iter
    (fun r ->
      if !remaining > 0 then begin
        let fill = min !remaining r.q in
        remaining := !remaining - fill;
        r.q <- r.q - fill;
        trades := (r.id, id, r.price, fill) :: !trades
      end)
    (List.sort order (List.filter eligible !resting));
  resting := List.filter (fun r -> r.q > 0) !resting;
  if !remaining > 0 then
    resting := { seq; id; side; price; q = !remaining } :: !resting;
  List.rev !trades

let fail step msg =
  Printf.printf "FAIL  step %d: %s\n" step msg;
  exit 1

let total levels =
  Book.Prices.fold
    (fun _ q acc -> Queue.fold (fun a (o : Types.order) -> a + o.qty) acc q)
    levels 0

let () =
  Random.init 42;
  let book = ref (Book.empty ()) and resting = ref [] in
  let live = ref [] and next_id = ref 0 and trade_count = ref 0 in
  for step = 1 to 5000 do
    if Random.int 5 = 0 && !live <> [] then begin
      let id, side, price = List.nth !live (Random.int (List.length !live)) in
      let b, ok = Book.cancel !book ~side ~price ~id in
      book := b;
      let present = List.exists (fun r -> r.id = id) !resting in
      resting := List.filter (fun r -> r.id <> id) !resting;
      if ok <> present then fail step "cancel result differs from reference"
    end
    else begin
      incr next_id;
      let id = !next_id in
      let side = if Random.bool () then Types.Buy else Types.Sell in
      let price = 95 + Random.int 11 and qty = 1 + Random.int 10 in
      let o : Types.order = { id; side; price; qty } in
      let b, ts = Book.submit !book o in
      book := b;
      let got =
        List.map (fun (t : Types.trade) -> (t.maker_id, t.taker_id, t.price, t.qty)) ts
      in
      let want = model_submit resting step id side price qty in
      if got <> want then fail step "trades differ from reference";
      trade_count := !trade_count + List.length got;
      live := (id, side, price) :: !live
    end;
    let b = !book in
    (match Book.Prices.max_binding_opt b.Book.bids, Book.best_ask b with
     | Some (bp, _), Some (ap, _) when bp >= ap -> fail step "book is crossed"
     | _ -> ());
    if Book.Prices.exists (fun _ q -> Queue.is_empty q) b.Book.bids
       || Book.Prices.exists (fun _ q -> Queue.is_empty q) b.Book.asks
    then fail step "empty price level left in book";
    let model_total = List.fold_left (fun a r -> a + r.q) 0 !resting in
    if total b.Book.bids + total b.Book.asks <> model_total then
      fail step "resting quantity differs from reference"
  done;
  Printf.printf "PASS  stress: 5000 random steps, %d trades match reference\n"
    !trade_count
