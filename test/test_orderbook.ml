open Orderbook

let o id side price qty : Types.order = { id; side; price; qty }

let run orders =
  List.fold_left
    (fun (book, acc) ord ->
      let book, ts = Book.submit book ord in
      (book, acc @ ts))
    ((Book.empty ()), []) orders

let tuples ts =
  List.map (fun (t : Types.trade) -> (t.maker_id, t.taker_id, t.price, t.qty)) ts

let best_ask_qty book =
  match Book.best_ask book with Some (_, q) -> (Queue.peek q).qty | None -> 0

let best_bid book =
  match Book.Prices.max_binding_opt book.Book.bids with
  | Some (p, q) -> Some (p, (Queue.peek q).qty)
  | None -> None

let check name ok =
  if ok then Printf.printf "PASS  %s\n" name
  else (Printf.printf "FAIL  %s\n" name; exit 1)

let () =
  (* 1. partial fill leaves the rest of the sell in the book *)
  let book, ts = run [ o 1 Sell 100 10; o 2 Buy 101 4 ] in
  check "partial fill: trade at maker price"
    (tuples ts = [ (1, 2, 100, 4) ]);
  check "partial fill: remainder rests" (best_ask_qty book = 6);

  (* 2. buy sweeps several orders, oldest first, then the next price *)
  let book, ts =
    run [ o 1 Sell 100 5; o 2 Sell 100 5; o 3 Sell 101 5; o 4 Buy 101 12 ]
  in
  check "sweep: time priority then next price"
    (tuples ts = [ (1, 4, 100, 5); (2, 4, 100, 5); (3, 4, 101, 2) ]);
  check "sweep: 3 left at 101"
    (Book.best_ask book |> Option.map fst = Some 101 && best_ask_qty book = 3);

  (* 3. orders that do not cross just rest *)
  let book, ts = run [ o 1 Sell 100 5; o 2 Buy 99 5 ] in
  check "no cross: no trades" (ts = []);
  check "no cross: bid rests" (best_bid book = Some (99, 5));

  (* 4. leftover of an aggressive buy rests as a bid *)
  let book, ts = run [ o 1 Sell 100 4; o 2 Buy 101 10 ] in
  check "leftover: one trade" (tuples ts = [ (1, 2, 100, 4) ]);
  check "leftover: bid rests at 101"
    (best_bid book = Some (101, 6) && Book.best_ask book = None);

  (* 5. a sell can hit resting bids too *)
  let _, ts = run [ o 1 Buy 100 10; o 2 Sell 99 4 ] in
  check "sell hits bid at bid price" (tuples ts = [ (1, 2, 100, 4) ])
