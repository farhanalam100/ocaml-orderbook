open Orderbook

let side_of_string = function
  | "BUY" -> Some Types.Buy
  | "SELL" -> Some Types.Sell
  | _ -> None

let print_trade (t : Types.trade) =
  Printf.printf "TRADE maker=%d taker=%d price=%d qty=%d\n"
    t.maker_id t.taker_id t.price t.qty

let error line_no msg = Printf.printf "ERROR line %d: %s\n" line_no msg

(* Turn one input line into a command: Ok None for blanks and comments. *)
let parse_line line =
  let words =
    String.split_on_char ' ' (String.trim line) |> List.filter (fun s -> s <> "")
  in
  match words with
  | [] -> Ok None
  | w :: _ when w.[0] = '#' -> Ok None
  | [ ((("LIMIT" | "IOC" | "FOK") as cmd)); id; side; price; qty ] -> (
      match
        (int_of_string_opt id, side_of_string side,
         int_of_string_opt price, int_of_string_opt qty)
      with
      | Some id, Some side, Some price, Some qty when price > 0 && qty > 0 ->
          Ok
            (Some
               (match cmd with
                | "LIMIT" -> Engine.Limit { id; side; price; qty }
                | "IOC" -> Engine.Ioc { id; side; price; qty }
                | _ -> Engine.Fok { id; side; price; qty }))
      | _ -> Error ("bad " ^ cmd ^ " order"))
  | [ "MARKET"; id; side; qty ] -> (
      match (int_of_string_opt id, side_of_string side, int_of_string_opt qty) with
      | Some id, Some side, Some qty when qty > 0 ->
          Ok (Some (Engine.Market { id; side; qty }))
      | _ -> Error "bad MARKET order")
  | [ "CANCEL"; id ] -> (
      match int_of_string_opt id with
      | Some id -> Ok (Some (Engine.Cancel { id }))
      | None -> Error "bad CANCEL")
  | _ -> Error "cannot parse line"

let print_outcome line_no cmd (o : Engine.outcome) =
  List.iter print_trade o.trades;
  let id = Engine.cmd_id cmd in
  match o.status with
  | Engine.Ok -> ()
  | Expired qty -> Printf.printf "EXPIRED %d qty=%d\n" id qty
  | Killed -> Printf.printf "KILLED %d\n" id
  | Cancel_ok -> Printf.printf "CANCEL %d ok\n" id
  | Cancel_unknown -> Printf.printf "CANCEL %d unknown\n" id
  | Duplicate_id -> error line_no "duplicate order id"

let print_book book =
  let show name = function
    | Some (price, q) ->
        let qty = Queue.fold (fun a (o : Types.order) -> a + o.qty) 0 q in
        Printf.printf "%s: %d x %d\n" name price qty
    | None -> Printf.printf "%s: none\n" name
  in
  show "best bid" (Book.best_bid book);
  show "best ask" (Book.best_ask book)

let usage () =
  prerr_endline "usage: orderbook [--journal FILE [--no-sync] [--status]] [orders.txt]";
  exit 2

let () =
  let journal = ref None and input = ref None in
  let status = ref false and sync = ref true in
  let rec parse = function
    | [] -> ()
    | "--journal" :: path :: rest -> journal := Some path; parse rest
    | "--status" :: rest -> status := true; parse rest
    | "--no-sync" :: rest -> sync := false; parse rest
    | path :: rest when path <> "" && path.[0] <> '-' && !input = None ->
        input := Some path; parse rest
    | _ -> usage ()
  in
  parse (List.tl (Array.to_list Sys.argv));
  if !status && !journal = None then usage ();
  let engine, exec, close =
    match !journal with
    | None ->
        let e = Engine.create () in
        (e, Engine.apply e, fun () -> ())
    | Some path -> (
        match Store.open_ ~sync:!sync path with
        | Error msg -> prerr_endline ("journal error: " ^ msg); exit 1
        | Ok s ->
            let r = s.Store.recovered in
            Printf.eprintf "journal: recovered %d commands" r.Journal.applied;
            if r.Journal.torn_tail_bytes > 0 then
              Printf.eprintf " (discarded %d bytes of unfinished write)" r.Journal.torn_tail_bytes;
            prerr_newline ();
            (Store.engine s, Store.exec s, fun () -> Store.close s))
  in
  Fun.protect ~finally:close (fun () ->
      if not !status then begin
        let ic = match !input with Some p -> open_in p | None -> stdin in
        let line_no = ref 0 in
        (try
           while true do
             let line = input_line ic in
             incr line_no;
             match parse_line line with
             | Ok None -> ()
             | Ok (Some cmd) -> print_outcome !line_no cmd (exec cmd)
             | Error msg -> error !line_no msg
           done
         with End_of_file -> ())
      end;
      print_book engine.Engine.book)
