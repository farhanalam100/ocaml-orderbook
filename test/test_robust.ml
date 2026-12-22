open Orderbook

let o id side price qty : Types.order = { id; side; price; qty }

let check name ok =
  if ok then Printf.printf "PASS  %s\n" name
  else (Printf.printf "FAIL  %s\n" name; exit 1)

let () =
  (* A duplicate id is rejected and leaves the book untouched. *)
  let book = Book.empty () in
  check "first order with id 1 accepted"
    (Book.submit_checked book (o 1 Sell 100 5) = Ok []);
  check "duplicate id rejected"
    (Book.submit_checked book (o 1 Buy 100 5) = Error `Duplicate_id);
  check "rejected order did not trade or rest"
    (match Book.best_ask book with
     | Some (100, q) -> (Queue.peek q).qty = 5 && Book.best_bid book = None
     | _ -> false);
  check "original order 1 can still be cancelled" (Book.cancel book ~id:1);
  check "id can be reused once the order is gone"
    (Book.submit_checked book (o 1 Sell 100 5) = Ok []);

  (* Cancelled orders stuck behind a live one must not pile up forever. *)
  let book = Book.empty () in
  ignore (Book.submit book (o 1 Sell 100 5));
  for i = 2 to 10_001 do
    ignore (Book.submit book (o i Sell 100 1));
    ignore (Book.cancel book ~id:i)
  done;
  check "10,000 cancels behind one live order stay bounded"
    (Book.queued_orders book < 2_000);
  check "live order survived compaction"
    (match Book.best_ask book with
     | Some (100, q) -> (Queue.peek q).id = 1 && (Queue.peek q).qty = 5
     | _ -> false);
  let ts = Book.submit book (o 20_000 Buy 100 5) in
  check "still matches correctly after compaction"
    (List.length ts = 1 && (List.hd ts).maker_id = 1)
