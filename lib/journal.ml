(* Write-ahead log of commands. One record per line:

     <seq>|<payload>|<checksum>

   seq starts at 1 and increases by 1. The checksum covers "<seq>|<payload>", so
   a half-written or damaged record is detected. Only commands are logged, never
   results: replaying the commands through Engine reproduces the results. *)

let side_char = function Types.Buy -> 'B' | Types.Sell -> 'S'

let payload = function
  | Engine.Limit { id; side; price; qty } ->
      Printf.sprintf "L %d %c %d %d" id (side_char side) price qty
  | Engine.Market { id; side; qty } -> Printf.sprintf "M %d %c %d" id (side_char side) qty
  | Engine.Ioc { id; side; price; qty } ->
      Printf.sprintf "I %d %c %d %d" id (side_char side) price qty
  | Engine.Fok { id; side; price; qty } ->
      Printf.sprintf "F %d %c %d %d" id (side_char side) price qty
  | Engine.Cancel { id } -> Printf.sprintf "C %d" id

let digest s = String.sub (Digest.to_hex (Digest.string s)) 0 8

let encode seq cmd =
  let body = Printf.sprintf "%d|%s" seq (payload cmd) in
  body ^ "|" ^ digest body

let parse_side = function "B" -> Some Types.Buy | "S" -> Some Types.Sell | _ -> None

let parse_payload s =
  let ( let* ) = Option.bind in
  match String.split_on_char ' ' s with
  | [ ("L" | "I" | "F") as k; id; side; price; qty ] ->
      let* id = int_of_string_opt id in
      let* side = parse_side side in
      let* price = int_of_string_opt price in
      let* qty = int_of_string_opt qty in
      if price <= 0 || qty <= 0 then None
      else
        Some
          (match k with
           | "L" -> Engine.Limit { id; side; price; qty }
           | "I" -> Engine.Ioc { id; side; price; qty }
           | _ -> Engine.Fok { id; side; price; qty })
  | [ "M"; id; side; qty ] ->
      let* id = int_of_string_opt id in
      let* side = parse_side side in
      let* qty = int_of_string_opt qty in
      if qty <= 0 then None else Some (Engine.Market { id; side; qty })
  | [ "C"; id ] ->
      let* id = int_of_string_opt id in
      Some (Engine.Cancel { id })
  | _ -> None

let decode line =
  match String.split_on_char '|' line with
  | [ seq; pl; sum ] ->
      if digest (seq ^ "|" ^ pl) <> sum then Error "checksum mismatch"
      else (
        match (int_of_string_opt seq, parse_payload pl) with
        | Some s, Some c -> Ok (s, c)
        | _ -> Error "malformed record")
  | _ -> Error "malformed record"

type report = {
  applied : int;  (* records replayed *)
  valid_bytes : int;  (* length of the good prefix of the file *)
  torn_tail_bytes : int;  (* bytes after the good prefix *)
  corrupt_line : int option;  (* a bad record with more data after it *)
}

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in ic)
    (fun () -> really_input_string ic (in_channel_length ic))

(* Replay the log into a fresh engine. Does not modify the file.
   - A partial last record (no newline, or a bad final record) is a torn tail:
     the process died mid-write, so it is ignored.
   - A bad record with more data after it is corruption: replay stops there and
     it is reported, because later records cannot be trusted. *)
let recover path =
  let eng = Engine.create () in
  if not (Sys.file_exists path) then
    (eng, { applied = 0; valid_bytes = 0; torn_tail_bytes = 0; corrupt_line = None })
  else begin
    let data = read_file path in
    let len = String.length data in
    let finish pos applied corrupt =
      (eng, { applied; valid_bytes = pos; torn_tail_bytes = len - pos; corrupt_line = corrupt })
    in
    let rec go pos n =
      match String.index_from_opt data pos '\n' with
      | None -> finish pos n None
      | Some nl -> (
          let line = String.sub data pos (nl - pos) in
          match decode line with
          | Ok (seq, cmd) when seq = n + 1 ->
              ignore (Engine.apply eng cmd);
              go (nl + 1) (n + 1)
          | _ -> if nl + 1 >= len then finish pos n None else finish pos n (Some (n + 1)))
    in
    go 0 0
  end

type writer = {
  oc : out_channel;
  fd : Unix.file_descr;
  mutable next_seq : int;
  sync : bool;
  mutable commits : int;  (* number of commit calls: one sync each when sync is on *)
}

let open_writer ~sync path ~next_seq =
  let oc = open_out_gen [ Open_wronly; Open_append; Open_creat; Open_binary ] 0o644 path in
  { oc; fd = Unix.descr_of_out_channel oc; next_seq; sync; commits = 0 }

(* Put a record into the channel's buffer. It is NOT durable until [commit]. *)
let append_nosync w cmd =
  output_string w.oc (encode w.next_seq cmd);
  output_char w.oc '\n';
  w.next_seq <- w.next_seq + 1

(* Push everything buffered to the operating system and, if sync is on, to disk.
   One call can cover many records: that is group commit. *)
let commit w =
  flush w.oc;
  if w.sync then Unix.fsync w.fd;
  w.commits <- w.commits + 1

(* One record, durable (if sync) before this returns. *)
let append w cmd =
  append_nosync w cmd;
  commit w

let close w =
  flush w.oc;
  if w.sync then Unix.fsync w.fd;
  close_out w.oc
