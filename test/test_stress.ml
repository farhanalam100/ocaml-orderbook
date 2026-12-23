open Orderbook

(* Naive reference matcher: a plain list, sorted on every order. *)
type rest = { seq : int; id : int; side : Types.side; price : int; mutable q : int }

type kind = Gtc | Ioc | Fok

let model_submit resting seq id side price qty kind =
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
  let candidates = List.sort order (List.filter eligible !resting) in
  let available = List.fold_left (fun a r -> a + r.q) 0 candidates in
  if kind = Fok && available < qty then []
  else begin
    let trades = ref [] and remaining = ref qty in
    List.iter
      (fun r ->
        if !remaining > 0 then begin
          let fill = min !remaining r.q in
          remaining := !remaining - fill;
          r.q <- r.q - fill;
          trades := (r.id, id, r.price, fill) :: !trades
        end)
      candidates;
    resting := List.filter (fun r -> r.q > 0) !resting;
    if kind = Gtc && !remaining > 0 then
      resting := { seq; id; side; price; q = !remaining } :: !resting;
    List.rev !trades
  end

let fail step msg =
  Printf.printf "FAIL  step %d: %s\n" step msg;
  exit 1

let total levels =
  Book.Prices.fold
    (fun _ q acc ->
      Queue.fold (fun a (o : Types.order) -> a + o.qty) acc q)
    levels 0

let () =
  Random.init 42;
  let book = Book.empty () and resting = ref [] in
  let live = ref [] and next_id = ref 0 and trade_count = ref 0 in
  let n_ioc = ref 0 and n_fok = ref 0 and n_fok_killed = ref 0 in
  for step = 1 to 5000 do
    if Random.int 5 = 0 && !live <> [] then begin
      let id = List.nth !live (Random.int (List.length !live)) in
      let ok = Book.cancel book ~id in
      let present = List.exists (fun r -> r.id = id) !resting in
      resting := List.filter (fun r -> r.id <> id) !resting;
      if ok <> present then fail step "cancel result differs from reference"
    end
    else begin
      incr next_id;
      let id = !next_id in
      let side = if Random.bool () then Types.Buy else Types.Sell in
      let price = 95 + Random.int 11 and qty = 1 + Random.int 10 in
      let kind =
        match Random.int 10 with 0 | 1 -> Ioc | 2 | 3 -> Fok | _ -> Gtc
      in
      let o : Types.order = { id; side; price; qty } in
      let ts =
        match kind with
        | Gtc -> Book.submit book o
        | Ioc -> incr n_ioc; Book.submit_ioc book o
        | Fok -> incr n_fok; Book.submit_fok book o
      in
      let got =
        List.map (fun (t : Types.trade) -> (t.maker_id, t.taker_id, t.price, t.qty)) ts
      in
      let want = model_submit resting step id side price qty kind in
      if got <> want then fail step "trades differ from reference";
      if kind = Fok then begin
        let filled = List.fold_left (fun a (_, _, _, q) -> a + q) 0 got in
        if filled = 0 then incr n_fok_killed
        else if filled <> qty then fail step "fok was only partly filled"
      end;
      trade_count := !trade_count + List.length got;
      live := id :: !live
    end;
    (match Book.best_bid book, Book.best_ask book with
     | Some (bp, _), Some (ap, _) when bp >= ap -> fail step "book is crossed"
     | _ -> ());
    if Book.Prices.exists (fun _ q -> Queue.is_empty q) book.Book.bids
       || Book.Prices.exists (fun _ q -> Queue.is_empty q) book.Book.asks
    then fail step "empty price level left in book";
    let model_total = List.fold_left (fun a r -> a + r.q) 0 !resting in
    if total book.Book.bids + total book.Book.asks <> model_total then
      fail step "resting quantity differs from reference"
  done;
  Printf.printf
    "PASS  stress: 5000 random steps (%d IOC, %d FOK of which %d killed), %d trades match reference\n"
    !n_ioc !n_fok !n_fok_killed !trade_count
