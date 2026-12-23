open Orderbook

(* Naive reference matcher: a plain list, sorted on every order.
   Shared by the fixed-seed stress test and the QCheck property tests. *)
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

let total levels =
  Book.Prices.fold
    (fun _ q acc ->
      Queue.fold (fun a (o : Types.order) -> a + o.qty) acc q)
    levels 0

(* The book's invariants, checked against the reference. None means all hold. *)
let invariant_error (book : Book.t) resting =
  let dead_front _ q =
    match Queue.peek_opt q with Some (o : Types.order) -> o.qty = 0 | None -> false
  in
  match Book.best_bid book, Book.best_ask book with
  | Some (bp, _), Some (ap, _) when bp >= ap -> Some "book is crossed"
  | _ ->
      if Book.Prices.exists (fun _ q -> Queue.is_empty q) book.Book.bids
         || Book.Prices.exists (fun _ q -> Queue.is_empty q) book.Book.asks
      then Some "empty price level left in book"
      else if Book.Prices.exists dead_front book.Book.bids
              || Book.Prices.exists dead_front book.Book.asks
      then Some "a cancelled order is at the front of a queue"
      else if total book.Book.bids + total book.Book.asks
              <> List.fold_left (fun a r -> a + r.q) 0 !resting
      then Some "resting quantity differs from reference"
      else None
