module Prices = Map.Make (Int)

open Types

type t = {
  bids : order Queue.t Prices.t;
  asks : order Queue.t Prices.t;
  index : (int, order) Hashtbl.t;  (* id -> resting order *)
}

let empty () =
  { bids = Prices.empty; asks = Prices.empty; index = Hashtbl.create 4096 }

let best_ask book = Prices.min_binding_opt book.asks

(* Drop cancelled orders (qty = 0) from the front of a queue. *)
let rec clean_head q =
  match Queue.peek_opt q with
  | Some (o : order) when o.qty = 0 ->
      ignore (Queue.pop q);
      clean_head q
  | _ -> ()

let add book (order : order) =
  let enqueue level =
    let q = match level with Some q -> q | None -> Queue.create () in
    Queue.add order q;
    Some q
  in
  Hashtbl.replace book.index order.id order;
  match order.side with
  | Buy -> { book with bids = Prices.update order.price enqueue book.bids }
  | Sell -> { book with asks = Prices.update order.price enqueue book.asks }

let crosses (o : order) price =
  match o.side with Buy -> price <= o.price | Sell -> price >= o.price

let best_opposite book (o : order) =
  match o.side with
  | Buy -> Prices.min_binding_opt book.asks
  | Sell -> Prices.max_binding_opt book.bids

let remove_level book (o : order) price =
  match o.side with
  | Buy -> { book with asks = Prices.remove price book.asks }
  | Sell -> { book with bids = Prices.remove price book.bids }

let rec match_order book (o : order) trades =
  if o.qty = 0 then (book, List.rev trades)
  else
    match best_opposite book o with
    | Some (price, q) when crosses o price ->
        let maker : order = Queue.peek q in
        let fill = min o.qty maker.qty in
        o.qty <- o.qty - fill;
        maker.qty <- maker.qty - fill;
        let trade = { maker_id = maker.id; taker_id = o.id; price; qty = fill } in
        if maker.qty = 0 then begin
          ignore (Queue.pop q);
          Hashtbl.remove book.index maker.id;
          clean_head q
        end;
        let book = if Queue.is_empty q then remove_level book o price else book in
        match_order book o (trade :: trades)
    | _ -> (book, List.rev trades)

let submit book (o : order) =
  let book, trades = match_order book o [] in
  let book = if o.qty > 0 then add book o else book in
  (book, trades)

(* side and price are kept so callers do not change; the index makes them unnecessary. *)
let cancel book ~side:(_ : side) ~price:(_ : int) ~id =
  match Hashtbl.find_opt book.index id with
  | None -> (book, false)
  | Some (o : order) ->
      Hashtbl.remove book.index id;
      o.qty <- 0;
      let levels = match o.side with Buy -> book.bids | Sell -> book.asks in
      (match Prices.find_opt o.price levels with
       | None -> (book, true)
       | Some q ->
           clean_head q;
           if Queue.is_empty q then begin
             let levels = Prices.remove o.price levels in
             let book =
               match o.side with
               | Buy -> { book with bids = levels }
               | Sell -> { book with asks = levels }
             in
             (book, true)
           end
           else (book, true))

(* A market order trades at any price; whatever is left over is dropped. *)
let submit_market book (o : order) =
  let price = match o.side with Buy -> max_int | Sell -> 0 in
  match_order book { o with price } []
