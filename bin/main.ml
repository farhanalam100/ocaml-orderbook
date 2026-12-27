open Orderbook

let print_trade (t : Types.trade) =
  Printf.printf "TRADE maker=%d taker=%d price=%d qty=%d\n"
    t.maker_id t.taker_id t.price t.qty

let error line_no msg = Printf.printf "ERROR line %d: %s\n" line_no msg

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

type item = Cmd of int * Engine.cmd | Bad of int * string

let usage () =
  prerr_endline "usage: orderbook [--journal FILE [--no-sync] [--batch N] [--status]] [orders.txt]";
  exit 2

let () =
  let journal = ref None and input = ref None in
  let status = ref false and sync = ref true and batch = ref 1 in
  let rec parse = function
    | [] -> ()
    | "--journal" :: path :: rest -> journal := Some path; parse rest
    | "--status" :: rest -> status := true; parse rest
    | "--no-sync" :: rest -> sync := false; parse rest
    | "--batch" :: n :: rest -> (
        match int_of_string_opt n with
        | Some k when k >= 1 -> batch := k; parse rest
        | _ -> usage ())
    | path :: rest when path <> "" && path.[0] <> '-' && !input = None ->
        input := Some path; parse rest
    | _ -> usage ()
  in
  parse (List.tl (Array.to_list Sys.argv));
  if !status && !journal = None then usage ();
  let engine, exec_batch, close =
    match !journal with
    | None ->
        let e = Engine.create () in
        let run cmds =
          List.rev (List.fold_left (fun acc c -> Engine.apply e c :: acc) [] cmds)
        in
        (e, run, fun () -> ())
    | Some path -> (
        match Store.open_ ~sync:!sync path with
        | Error msg -> prerr_endline ("journal error: " ^ msg); exit 1
        | Ok s ->
            let r = s.Store.recovered in
            Printf.eprintf "journal: recovered %d commands" r.Journal.applied;
            if r.Journal.torn_tail_bytes > 0 then
              Printf.eprintf " (discarded %d bytes of unfinished write)" r.Journal.torn_tail_bytes;
            prerr_newline ();
            (Store.engine s, Store.exec_batch s, fun () -> Store.close s))
  in
  Fun.protect ~finally:close (fun () ->
      if not !status then begin
        let ic = match !input with Some p -> open_in p | None -> stdin in
        let line_no = ref 0 in
        let pending = ref [] and n_cmds = ref 0 in
        (* Run the pending commands as one batch, then print in input order. *)
        let flush_pending () =
          let items = List.rev !pending in
          pending := [];
          n_cmds := 0;
          let cmds = List.filter_map (function Cmd (_, c) -> Some c | Bad _ -> None) items in
          let outcomes = ref (exec_batch cmds) in
          List.iter
            (function
              | Bad (ln, msg) -> error ln msg
              | Cmd (ln, c) -> (
                  match !outcomes with
                  | o :: rest -> outcomes := rest; print_outcome ln c o
                  | [] -> assert false))
            items
        in
        (try
           while true do
             let line = input_line ic in
             incr line_no;
             (match Protocol.parse_command line with
              | Ok None -> ()
              | Ok (Some cmd) -> pending := Cmd (!line_no, cmd) :: !pending; incr n_cmds
              | Error msg -> pending := Bad (!line_no, msg) :: !pending);
             if !pending <> [] && (!n_cmds >= !batch || !batch = 1) then flush_pending ()
           done
         with End_of_file -> ());
        flush_pending ()
      end;
      print_book engine.Engine.book)
