open Orderbook

let o id side price qty : Types.order = { id; side; price; qty }

let check name ok =
  if ok then Printf.printf "PASS  %s\n" name
  else (Printf.printf "FAIL  %s\n" name; exit 1)

let tuples ts =
  List.map (fun (t : Types.trade) -> (t.maker_id, t.taker_id, t.price, t.qty)) ts

let ask_qty book =
  match Book.best_ask book with
  | Some (_, q) -> Queue.fold (fun a (m : Types.order) -> a + m.qty) 0 q
  | None -> 0

let rest book orders =
  List.iter (fun x -> ignore (Book.submit book x)) orders

let () =
  (* IOC: partial fill, remainder is cancelled and never rests *)
  let book = Book.empty () in
  rest book [ o 1 Sell 100 5 ];
  let taker = o 2 Buy 101 8 in
  let ts = Book.submit_ioc book taker in
  check "ioc: fills what crosses" (tuples ts = [ (1, 2, 100, 5) ]);
  check "ioc: remainder is cancelled, not resting"
    (Book.best_bid book = None && Book.best_ask book = None && taker.qty = 3);

  (* IOC that does not cross does nothing *)
  let book = Book.empty () in
  rest book [ o 1 Sell 100 5 ];
  let ts = Book.submit_ioc book (o 2 Buy 99 5) in
  check "ioc: no cross, no trade, nothing rests"
    (ts = [] && Book.best_bid book = None && ask_qty book = 5);

  (* IOC respects its limit price *)
  let book = Book.empty () in
  rest book [ o 1 Sell 100 5; o 2 Sell 102 5 ];
  let ts = Book.submit_ioc book (o 3 Buy 101 10) in
  check "ioc: does not trade through its limit"
    (tuples ts = [ (1, 3, 100, 5) ] && Book.best_ask book |> Option.map fst = Some 102);

  (* FOK: enough liquidity across two levels *)
  let book = Book.empty () in
  rest book [ o 1 Sell 100 5; o 2 Sell 101 5 ];
  let ts = Book.submit_fok book (o 3 Buy 101 8) in
  check "fok: fills completely across levels"
    (tuples ts = [ (1, 3, 100, 5); (2, 3, 101, 3) ]);
  check "fok: remainder stays at the maker" (ask_qty book = 2);

  (* FOK: not enough liquidity, nothing happens *)
  let book = Book.empty () in
  rest book [ o 1 Sell 100 5 ];
  let taker = o 2 Buy 101 8 in
  let ts = Book.submit_fok book taker in
  check "fok: killed when liquidity is short" (ts = []);
  check "fok: kill leaves book and order untouched"
    (ask_qty book = 5 && Book.best_bid book = None && taker.qty = 8);

  (* FOK: liquidity beyond the limit price does not count *)
  let book = Book.empty () in
  rest book [ o 1 Sell 100 5; o 2 Sell 102 5 ];
  let ts = Book.submit_fok book (o 3 Buy 101 8) in
  check "fok: ignores liquidity beyond its limit" (ts = [] && ask_qty book = 5);

  (* FOK: exact quantity succeeds *)
  let book = Book.empty () in
  rest book [ o 1 Sell 100 5 ];
  let ts = Book.submit_fok book (o 2 Buy 100 5) in
  check "fok: exact quantity fills"
    (tuples ts = [ (1, 2, 100, 5) ] && Book.best_ask book = None);

  (* FOK: cancelled orders are not liquidity *)
  let book = Book.empty () in
  rest book [ o 1 Sell 100 5; o 2 Sell 100 5 ];
  ignore (Book.cancel book ~id:1);
  let ts = Book.submit_fok book (o 3 Buy 100 8) in
  check "fok: cancelled orders do not count" (ts = [] && ask_qty book = 5);
  let ts = Book.submit_fok book (o 4 Buy 100 5) in
  check "fok: live order still fills" (tuples ts = [ (2, 4, 100, 5) ]);

  (* FOK on the sell side walks the bids downwards *)
  let book = Book.empty () in
  rest book [ o 1 Buy 100 5; o 2 Buy 99 5 ];
  let ts = Book.submit_fok book (o 3 Sell 99 8) in
  check "fok: sell side fills best bid first"
    (tuples ts = [ (1, 3, 100, 5); (2, 3, 99, 3) ]);

  (* IOC and FOK orders are never resting, so they cannot be cancelled *)
  let book = Book.empty () in
  rest book [ o 1 Sell 100 5 ];
  ignore (Book.submit_ioc book (o 2 Buy 99 5));
  check "ioc/fok ids are not cancellable" (not (Book.cancel book ~id:2))
