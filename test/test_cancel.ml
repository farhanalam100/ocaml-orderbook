open Orderbook

let o id side price qty : Types.order = { id; side; price; qty }

let check name ok =
  if ok then Printf.printf "PASS  %s\n" name
  else (Printf.printf "FAIL  %s\n" name; exit 1)

let makers ts = List.map (fun (t : Types.trade) -> t.maker_id) ts

let () =
  let book, _ = Book.submit (Book.empty ()) (o 1 Sell 100 5) in
  let book, _ = Book.submit book (o 2 Sell 100 5) in

  let book, ok = Book.cancel book ~side:Sell ~price:100 ~id:1 in
  check "cancel existing order" ok;

  let book, ts = Book.submit book (o 3 Buy 100 5) in
  check "cancelled order is skipped" (makers ts = [ 2 ]);

  let book, ok = Book.cancel book ~side:Sell ~price:100 ~id:99 in
  check "cancel unknown id returns false" (not ok);

  let book, _ = Book.submit book (o 4 Sell 101 3) in
  let book, ts = Book.submit_market book (o 5 Buy 0 10) in
  check "market order fills what exists" (makers ts = [ 4 ]);
  check "market order leftover is dropped"
    (Book.Prices.is_empty book.Book.bids && Book.best_ask book = None)
