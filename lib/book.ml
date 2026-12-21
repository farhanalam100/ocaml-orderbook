module Prices = Map.Make (Int)
type t = {
  bids : Types.order Queue.t Prices.t;
  asks : Types.order Queue.t Prices.t;
}
let empty = { bids = Prices.empty; asks = Prices.empty }
let best_ask book = Prices.min_binding_opt book.asks
let add book (order : Types.order) =
  let enqueue level =
    let q = match level with Some q -> q | None -> Queue.create () in
    Queue.add order q;
Some q
  in
  match order.side with
  | Buy -> { book with bids = Prices.update order.price enqueue book.bids }
  | Sell -> { book with asks = Prices.update order.price enqueue book.asks }
open Types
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
        let maker = Queue.peek q in
        let fill = min o.qty maker.qty in
        o.qty <- o.qty - fill;
        maker.qty <- maker.qty - fill;
        let trade = { maker_id = maker.id; taker_id = o.id; price; qty = fill } in
        if maker.qty = 0 then ignore (Queue.pop q);
        let book = if Queue.is_empty q then remove_level book o price else book in
        match_order book o (trade :: trades)
    | _ -> (book, List.rev trades)
let submit book (o : order) =
  let book, trades = match_order book o [] in
  let book = if o.qty > 0 then add book o else book in
  (book, trades)

let cancel book ~side ~price ~id =
  let levels = match side with Buy -> book.bids | Sell -> book.asks in
  match Prices.find_opt price levels with
  | None -> (book, false)
  | Some q ->
      let kept = Queue.create () in
      let found = ref false in
      Queue.iter
        (fun (o : order) -> if o.id = id then found := true else Queue.add o kept)
        q;
      if not !found then (book, false)
      else
        let levels =
          if Queue.is_empty kept then Prices.remove price levels
          else Prices.add price kept levels
        in
        let book =
          match side with
          | Buy -> { book with bids = levels }
          | Sell -> { book with asks = levels }
        in
        (book, true)

(* A market order trades at any price; whatever is left over is dropped. *)
let submit_market book (o : order) =
  let price = match o.side with Buy -> max_int | Sell -> 0 in
  match_order book { o with price } []
