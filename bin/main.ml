open Orderbook

let side_of_string = function
  | "BUY" -> Some Types.Buy
  | "SELL" -> Some Types.Sell
  | _ -> None

let print_trade (t : Types.trade) =
  Printf.printf "TRADE maker=%d taker=%d price=%d qty=%d\n"
    t.maker_id t.taker_id t.price t.qty

let error line_no msg = Printf.printf "ERROR line %d: %s\n" line_no msg

(* Each order id may be used once; the book relies on ids being unique. *)
let fresh seen line_no id =
  if Hashtbl.mem seen id then (error line_no "duplicate order id"; false)
  else (Hashtbl.add seen id (); true)

let process book seen line_no line =
  let words =
    String.split_on_char ' ' (String.trim line) |> List.filter (fun s -> s <> "")
  in
  match words with
  | [] -> ()
  | w :: _ when w.[0] = '#' -> ()
  | [ (("LIMIT" | "IOC" | "FOK") as cmd); id; side; price; qty ] -> (
      match
        (int_of_string_opt id, side_of_string side,
         int_of_string_opt price, int_of_string_opt qty)
      with
      | Some id, Some side, Some price, Some qty when price > 0 && qty > 0 ->
          if fresh seen line_no id then begin
            let o : Types.order = { id; side; price; qty } in
            match cmd with
            | "LIMIT" -> List.iter print_trade (Book.submit book o)
            | "IOC" ->
                List.iter print_trade (Book.submit_ioc book o);
                if o.qty > 0 then Printf.printf "EXPIRED %d qty=%d\n" id o.qty
            | _ ->
                List.iter print_trade (Book.submit_fok book o);
                if o.qty > 0 then Printf.printf "KILLED %d\n" id
          end
      | _ -> error line_no ("bad " ^ cmd ^ " order"))
  | [ "MARKET"; id; side; qty ] -> (
      match (int_of_string_opt id, side_of_string side, int_of_string_opt qty) with
      | Some id, Some side, Some qty when qty > 0 ->
          if fresh seen line_no id then
            List.iter print_trade
              (Book.submit_market book { id; side; price = 0; qty })
      | _ -> error line_no "bad MARKET order")
  | [ "CANCEL"; id ] -> (
      match int_of_string_opt id with
      | Some id ->
          Printf.printf "CANCEL %d %s\n" id
            (if Book.cancel book ~id then "ok" else "unknown")
      | None -> error line_no "bad CANCEL")
  | _ -> error line_no "cannot parse line"

let print_book book =
  let show name = function
    | Some (price, q) ->
        let qty = Queue.fold (fun a (o : Types.order) -> a + o.qty) 0 q in
        Printf.printf "%s: %d x %d\n" name price qty
    | None -> Printf.printf "%s: none\n" name
  in
  show "best bid" (Book.best_bid book);
  show "best ask" (Book.best_ask book)

let () =
  let ic =
    match Sys.argv with
    | [| _; path |] -> open_in path
    | [| _ |] -> stdin
    | _ -> prerr_endline "usage: orderbook [orders.txt]"; exit 2
  in
  let book = Book.empty () in
  let seen = Hashtbl.create 1024 in
  let line_no = ref 0 in
  (try
     while true do
       let line = input_line ic in
       incr line_no;
       process book seen !line_no line
     done
   with End_of_file -> ());
  print_book book
