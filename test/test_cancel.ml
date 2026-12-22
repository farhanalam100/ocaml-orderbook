open Orderbook

let o id side price qty : Types.order = { id; side; price; qty }

let check name ok =
  if ok then Printf.printf "PASS  %s\n" name
  else (Printf.printf "FAIL  %s\n" name; exit 1)

let makers ts = List.map (fun (t : Types.trade) -> t.maker_id) ts

let () =
  let book = Book.empty () in
  ignore (Book.submit book (o 1 Sell 100 5));
  ignore (Book.submit book (o 2 Sell 100 5));

  check "cancel existing order" (Book.cancel book ~id:1);

  let ts = Book.submit book (o 3 Buy 100 5) in
  check "cancelled order is skipped" (makers ts = [ 2 ]);

  check "cancel unknown id returns false" (not (Book.cancel book ~id:99));

  ignore (Book.submit book (o 4 Sell 101 3));
  let ts = Book.submit_market book (o 5 Buy 0 10) in
  check "market order fills what exists" (makers ts = [ 4 ]);
  check "market order leftover is dropped"
    (Book.Prices.is_empty book.Book.bids && Book.best_ask book = None)
