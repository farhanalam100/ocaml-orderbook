(* The engine turns commands into book operations. Matching is deterministic, so
   the same commands applied in the same order always give the same book. That
   is what lets the journal rebuild state by replay. *)

type cmd =
  | Limit of { id : int; side : Types.side; price : int; qty : int }
  | Market of { id : int; side : Types.side; qty : int }
  | Ioc of { id : int; side : Types.side; price : int; qty : int }
  | Fok of { id : int; side : Types.side; price : int; qty : int }
  | Cancel of { id : int }

type status =
  | Ok
  | Expired of int  (* IOC: unfilled quantity that was cancelled *)
  | Killed  (* FOK: could not be filled completely, nothing happened *)
  | Cancel_ok
  | Cancel_unknown
  | Duplicate_id

type outcome = { trades : Types.trade list; status : status }

type t = {
  book : Book.t;
  seen : (int, unit) Hashtbl.t;  (* every order id ever used; ids are single-use *)
}

let create () = { book = Book.empty (); seen = Hashtbl.create 4096 }

let cmd_id = function
  | Limit { id; _ } | Market { id; _ } | Ioc { id; _ } | Fok { id; _ } | Cancel { id } -> id

let fresh t id =
  if Hashtbl.mem t.seen id then false
  else (Hashtbl.add t.seen id (); true)

let duplicate = { trades = []; status = Duplicate_id }

let apply t cmd =
  match cmd with
  | Cancel { id } ->
      { trades = []; status = (if Book.cancel t.book ~id then Cancel_ok else Cancel_unknown) }
  | Limit { id; side; price; qty } ->
      if not (fresh t id) then duplicate
      else
        let o : Types.order = { id; side; price; qty } in
        { trades = Book.submit t.book o; status = Ok }
  | Market { id; side; qty } ->
      if not (fresh t id) then duplicate
      else
        let o : Types.order = { id; side; price = 0; qty } in
        { trades = Book.submit_market t.book o; status = Ok }
  | Ioc { id; side; price; qty } ->
      if not (fresh t id) then duplicate
      else
        let o : Types.order = { id; side; price; qty } in
        let trades = Book.submit_ioc t.book o in
        { trades; status = (if o.qty > 0 then Expired o.qty else Ok) }
  | Fok { id; side; price; qty } ->
      if not (fresh t id) then duplicate
      else
        let o : Types.order = { id; side; price; qty } in
        let trades = Book.submit_fok t.book o in
        { trades; status = (if o.qty > 0 then Killed else Ok) }

(* A plain-data picture of the live book, for comparing two engines in tests.
   Bids and asks as (price, [(id, remaining qty)]) in queue order, plus the
   number of ids ever used. *)
let snapshot t =
  let levels m =
    Book.Prices.fold
      (fun price q acc ->
        let live =
          Queue.fold
            (fun a (o : Types.order) -> if o.qty > 0 then (o.id, o.qty) :: a else a)
            [] q
          |> List.rev
        in
        if live = [] then acc else (price, live) :: acc)
      m []
    |> List.rev
  in
  (levels t.book.Book.bids, levels t.book.Book.asks, Hashtbl.length t.seen)
