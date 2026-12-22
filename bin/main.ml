open Orderbook

let () =
  let book = Book.empty () in
  let sell : Types.order = { id = 1; side = Sell; price = 100; qty = 10 } in
  let buy : Types.order = { id = 2; side = Buy; price = 101; qty = 4 } in
  ignore (Book.submit book sell);
  let trades = Book.submit book buy in
  List.iter
    (fun (t : Types.trade) ->
      Printf.printf "trade: %d @ %d (maker %d, taker %d)\n"
        t.qty t.price t.maker_id t.taker_id)
    trades;
  match Book.best_ask book with
  | Some (price, q) ->
    Printf.printf "best ask: %d, qty %d\n" price (Queue.peek q).qty
  | None -> print_endline "no asks"
