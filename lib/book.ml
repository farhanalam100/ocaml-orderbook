(* Contract
   - A book is single-threaded and mutable: submit and cancel change it in place.
   - The book takes ownership of every order passed to submit. It reduces o.qty
     as the order trades, so callers must not reuse or share an order record.
   - A cancelled order is marked dead (qty = 0) and removed lazily. Invariants:
     the front of every queue is a live order, and no price level is empty. *)
module Prices = Map.Make (Int)

open Types

type t = {
  mutable bids : order Queue.t Prices.t;
  mutable asks : order Queue.t Prices.t;
  index : (int, order) Hashtbl.t;  (* id -> resting order *)
  mutable dead : int;  (* cancelled orders still sitting in queues *)
}

let empty () =
  { bids = Prices.empty; asks = Prices.empty; index = Hashtbl.create 4096; dead = 0 }

let best_bid book = Prices.max_binding_opt book.bids
let best_ask book = Prices.min_binding_opt book.asks

(* Drop cancelled orders (qty = 0) from the front of a queue. *)
let rec clean_head book q =
  match Queue.peek_opt q with
  | Some (o : order) when o.qty = 0 ->
      ignore (Queue.pop q);
      book.dead <- book.dead - 1;
      clean_head book q
  | _ -> ()

(* Rebuild every queue without its cancelled orders. Cancelled orders that are
   not at the front of a queue are otherwise never freed, so a long run of
   place-then-cancel behind one resting order would grow memory without bound. *)
let compact book =
  let rebuild levels =
    Prices.filter_map
      (fun _ q ->
        let kept = Queue.create () in
        Queue.iter (fun (o : order) -> if o.qty > 0 then Queue.add o kept) q;
        if Queue.is_empty kept then None else Some kept)
      levels
  in
  book.bids <- rebuild book.bids;
  book.asks <- rebuild book.asks;
  book.dead <- 0

let add book (order : order) =
  let enqueue level =
    let q = match level with Some q -> q | None -> Queue.create () in
    Queue.add order q;
    Some q
  in
  Hashtbl.replace book.index order.id order;
  match order.side with
  | Buy -> book.bids <- Prices.update order.price enqueue book.bids
  | Sell -> book.asks <- Prices.update order.price enqueue book.asks

let crosses (o : order) price =
  match o.side with Buy -> price <= o.price | Sell -> price >= o.price

let best_opposite book (o : order) =
  match o.side with
  | Buy -> Prices.min_binding_opt book.asks
  | Sell -> Prices.max_binding_opt book.bids

let remove_level book (o : order) price =
  match o.side with
  | Buy -> book.asks <- Prices.remove price book.asks
  | Sell -> book.bids <- Prices.remove price book.bids

let rec match_order book (o : order) trades =
  if o.qty = 0 then List.rev trades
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
          clean_head book q
        end;
        if Queue.is_empty q then remove_level book o price;
        match_order book o (trade :: trades)
    | _ -> List.rev trades

(* Returns the trades this order caused; any unfilled quantity rests in the book. *)
let submit book (o : order) =
  let trades = match_order book o [] in
  if o.qty > 0 then add book o;
  trades

(* Returns true if a resting order with this id was cancelled. *)
let cancel book ~id =
  match Hashtbl.find_opt book.index id with
  | None -> false
  | Some (o : order) ->
      Hashtbl.remove book.index id;
      o.qty <- 0;
      book.dead <- book.dead + 1;
      let levels = match o.side with Buy -> book.bids | Sell -> book.asks in
      (match Prices.find_opt o.price levels with
       | None -> ()
       | Some q ->
           clean_head book q;
           if Queue.is_empty q then begin
             match o.side with
             | Buy -> book.bids <- Prices.remove o.price levels
             | Sell -> book.asks <- Prices.remove o.price levels
           end);
      (* Compact once dead orders outnumber live ones: O(n) work, but at most
         once per n cancels, so cancel stays O(1) amortised. *)
      if book.dead > 1024 && book.dead > Hashtbl.length book.index then compact book;
      true

(* A market order trades at any price; whatever is left over is dropped.
   It works on a copy, so the caller's order is left unchanged. *)
let submit_market book (o : order) =
  let price = match o.side with Buy -> max_int | Sell -> 0 in
  match_order book { o with price } []

(* Safe entry point: rejects an id that is already resting in the book, which
   would otherwise overwrite the index entry and make the old order impossible
   to cancel. [submit] stays unchecked for callers that guarantee unique ids. *)
let submit_checked book (o : order) =
  if Hashtbl.mem book.index o.id then Error `Duplicate_id
  else Ok (submit book o)

(* Number of orders physically held in queues, live or cancelled (for tests). *)
let queued_orders book =
  let count levels =
    Prices.fold (fun _ q acc -> acc + Queue.length q) levels 0
  in
  count book.bids + count book.asks

(* Immediate-or-cancel: trade whatever crosses at the limit price or better,
   then cancel the rest. Nothing rests in the book. Like submit, this reduces
   o.qty, so afterwards o.qty is the unfilled (cancelled) quantity. *)
let submit_ioc book (o : order) = match_order book o []

(* Quantity that an order could trade right now at its limit price or better.
   Stops counting as soon as it has enough. Cancelled orders have qty = 0, so
   they add nothing. *)
let available book (o : order) =
  let levels =
    match o.side with
    | Buy -> Prices.to_seq book.asks
    | Sell -> Prices.to_rev_seq book.bids
  in
  let rec go seq acc =
    if acc >= o.qty then acc
    else
      match seq () with
      | Seq.Nil -> acc
      | Seq.Cons ((price, q), rest) ->
          if crosses o price then
            go rest (Queue.fold (fun a (m : order) -> a + m.qty) acc q)
          else acc
  in
  go levels 0

(* Fill-or-kill: trade the whole quantity immediately, or do nothing at all.
   On a kill the book is unchanged and o.qty is left as it was. *)
let submit_fok book (o : order) =
  if available book o >= o.qty then match_order book o [] else []
