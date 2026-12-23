open Orderbook

(* A command sequence. Order ids are the 1-based position in the sequence, so a
   shrunk (shorter) sequence is still valid. [Cancel k] targets an earlier id. *)
type cmd =
  | Limit of Types.side * int * int  (* side, price, qty *)
  | Ioc of Types.side * int * int
  | Fok of Types.side * int * int
  | Cancel of int

let side_str = function Types.Buy -> "BUY" | Types.Sell -> "SELL"

let show_cmd = function
  | Limit (s, p, q) -> Printf.sprintf "LIMIT %s %d x%d" (side_str s) p q
  | Ioc (s, p, q) -> Printf.sprintf "IOC %s %d x%d" (side_str s) p q
  | Fok (s, p, q) -> Printf.sprintf "FOK %s %d x%d" (side_str s) p q
  | Cancel k -> Printf.sprintf "CANCEL #%d" k

let gen_cmd =
  let open QCheck.Gen in
  let side = map (fun b -> if b then Types.Buy else Types.Sell) bool in
  let order mk = map3 mk side (int_range 95 105) (int_range 1 10) in
  (* weights: 6 limit, 2 IOC, 2 FOK, 2 cancel *)
  int_range 0 11 >>= fun w ->
  if w < 6 then order (fun s p q -> Limit (s, p, q))
  else if w < 8 then order (fun s p q -> Ioc (s, p, q))
  else if w < 10 then order (fun s p q -> Fok (s, p, q))
  else map (fun k -> Cancel k) (int_range 0 1000)

(* Shrinking: first drop big chunks, then try removing each single command, so
   a failure is reduced to a sequence where every remaining command matters. *)
let shrink_cmds cmds yield =
  QCheck.Shrink.list cmds yield;
  List.iteri (fun i _ -> yield (List.filteri (fun j _ -> j <> i) cmds)) cmds

let arb_cmds =
  QCheck.make
    ~print:(fun cmds -> String.concat "; " (List.map show_cmd cmds))
    ~shrink:shrink_cmds
    QCheck.Gen.(list_size (int_range 1 60) gen_cmd)

let order_of id side price qty : Types.order = { id; side; price; qty }
let cancel_target step k = 1 + (k mod step)
let tuples ts =
  List.map (fun (t : Types.trade) -> (t.maker_id, t.taker_id, t.price, t.qty)) ts
let filled ts = List.fold_left (fun a (t : Types.trade) -> a + t.qty) 0 ts

(* Property 1: the book agrees with the reference matcher on every trade and
   every cancel result, and keeps all its invariants after every step. *)
let prop_matches_reference cmds =
  let book = Book.empty () and resting = ref [] in
  let submit step kind side price qty =
    let o = order_of step side price qty in
    let ts =
      match kind with
      | Model.Gtc -> Book.submit book o
      | Model.Ioc -> Book.submit_ioc book o
      | Model.Fok -> Book.submit_fok book o
    in
    let want = Model.model_submit resting step step side price qty kind in
    if tuples ts <> want then
      QCheck.Test.fail_reportf "step %d: trades differ from the reference" step
  in
  List.iteri
    (fun i cmd ->
      let step = i + 1 in
      (match cmd with
       | Limit (s, p, q) -> submit step Model.Gtc s p q
       | Ioc (s, p, q) -> submit step Model.Ioc s p q
       | Fok (s, p, q) -> submit step Model.Fok s p q
       | Cancel k ->
           let id = cancel_target step k in
           let ok = Book.cancel book ~id in
           let present = List.exists (fun (r : Model.rest) -> r.id = id) !resting in
           resting := List.filter (fun (r : Model.rest) -> r.id <> id) !resting;
           if ok <> present then
             QCheck.Test.fail_reportf
               "step %d: cancel %d returned %b but the reference says %b" step id ok present);
      match Model.invariant_error book resting with
      | Some msg -> QCheck.Test.fail_reportf "step %d: %s" step msg
      | None -> ())
    cmds;
  true

(* Property 2: IOC and FOK orders never rest, quantity is conserved, and a FOK
   is either filled completely or not at all. *)
let prop_ioc_fok_semantics cmds =
  let book = Book.empty () in
  List.iteri
    (fun i cmd ->
      let step = i + 1 in
      match cmd with
      | Limit (s, p, q) -> ignore (Book.submit book (order_of step s p q))
      | Cancel k -> ignore (Book.cancel book ~id:(cancel_target step k))
      | Ioc (s, p, q) | Fok (s, p, q) ->
          let is_fok = (match cmd with Fok _ -> true | _ -> false) in
          let o = order_of step s p q in
          let ts = if is_fok then Book.submit_fok book o else Book.submit_ioc book o in
          let f = filled ts in
          if f + o.qty <> q then
            QCheck.Test.fail_reportf "step %d: filled %d + unfilled %d <> %d" step f o.qty q;
          if is_fok && f <> 0 && f <> q then
            QCheck.Test.fail_reportf "step %d: FOK was partly filled (%d of %d)" step f q;
          if Book.cancel book ~id:step then
            QCheck.Test.fail_reportf "step %d: an IOC/FOK order was left resting" step)
    cmds;
  true

(* Property 3: each order's trades respect its limit price and price-time
   priority: best price first, and the earliest order first within a price. *)
let prop_price_time_priority cmds =
  let book = Book.empty () in
  let check step side limit ts =
    let within (t : Types.trade) =
      match side with Types.Buy -> t.price <= limit | Types.Sell -> t.price >= limit
    in
    if not (List.for_all within ts) then
      QCheck.Test.fail_reportf "step %d: traded through the limit price %d" step limit;
    let rec ordered = function
      | (a : Types.trade) :: ((b : Types.trade) :: _ as rest) ->
          let price_ok =
            match side with Types.Buy -> a.price <= b.price | Types.Sell -> a.price >= b.price
          in
          let time_ok = a.price <> b.price || a.maker_id < b.maker_id in
          if not (price_ok && time_ok) then
            QCheck.Test.fail_reportf
              "step %d: trades not in price-time order (maker %d then %d)"
              step a.maker_id b.maker_id;
          ordered rest
      | _ -> ()
    in
    ordered ts
  in
  List.iteri
    (fun i cmd ->
      let step = i + 1 in
      match cmd with
      | Cancel k -> ignore (Book.cancel book ~id:(cancel_target step k))
      | Limit (s, p, q) -> check step s p (Book.submit book (order_of step s p q))
      | Ioc (s, p, q) -> check step s p (Book.submit_ioc book (order_of step s p q))
      | Fok (s, p, q) -> check step s p (Book.submit_fok book (order_of step s p q)))
    cmds;
  true

let () =
  QCheck_base_runner.run_tests_main
    [ QCheck.Test.make ~count:2000 ~name:"book matches the reference matcher"
        arb_cmds prop_matches_reference;
      QCheck.Test.make ~count:2000 ~name:"IOC and FOK semantics"
        arb_cmds prop_ioc_fok_semantics;
      QCheck.Test.make ~count:2000 ~name:"price-time priority and limit price"
        arb_cmds prop_price_time_priority ]
