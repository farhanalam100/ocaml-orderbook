open Orderbook

let check name ok =
  if ok then Printf.printf "PASS  %s\n" name
  else (Printf.printf "FAIL  %s\n" name; exit 1)

(* A deterministic mix of every command type, including duplicate ids and
   cancels of unknown or already-gone orders. *)
let gen_cmds n seed =
  Random.init seed;
  let next = ref 0 in
  List.init n (fun _ ->
      let r = Random.int 12 in
      let side = if Random.bool () then Types.Buy else Types.Sell in
      let price = 95 + Random.int 11 and qty = 1 + Random.int 10 in
      if r < 2 && !next > 0 then Engine.Cancel { id = 1 + Random.int (!next + 2) }
      else if r = 11 && !next > 0 then
        Engine.Limit { id = 1 + Random.int !next; side; price; qty }
      else begin
        incr next;
        let id = !next in
        match r with
        | 2 -> Engine.Market { id; side; qty }
        | 3 -> Engine.Ioc { id; side; price; qty }
        | 4 -> Engine.Fok { id; side; price; qty }
        | _ -> Engine.Limit { id; side; price; qty }
      end)

let tmp () = Filename.temp_file "orderbook" ".journal"

let write_file path s =
  let oc = open_out_bin path in
  output_string oc s;
  close_out oc

let build_data cmds =
  let b = Buffer.create 4096 and ends = ref [] in
  List.iteri
    (fun i c ->
      Buffer.add_string b (Journal.encode (i + 1) c);
      Buffer.add_char b '\n';
      ends := Buffer.length b :: !ends)
    cmds;
  (Buffer.contents b, Array.of_list (0 :: List.rev !ends))

(* snaps.(k) = state after applying the first k commands to a fresh engine *)
let model_snapshots cmds =
  let e = Engine.create () in
  let snaps = ref [ Engine.snapshot e ] in
  List.iter
    (fun c ->
      ignore (Engine.apply e c);
      snaps := Engine.snapshot e :: !snaps)
    cmds;
  Array.of_list (List.rev !snaps)

let () =
  (* 1. encode/decode round trip, and tampering is caught *)
  let sample =
    Engine.
      [ Limit { id = 1; side = Types.Buy; price = 100; qty = 5 };
        Market { id = 2; side = Types.Sell; qty = 3 };
        Ioc { id = 3; side = Types.Buy; price = 101; qty = 2 };
        Fok { id = 4; side = Types.Sell; price = 99; qty = 7 };
        Cancel { id = 1 } ]
  in
  check "every command type survives encode/decode"
    (List.for_all (fun c -> Journal.decode (Journal.encode 7 c) = Ok (7, c)) sample);
  let line = Journal.encode 7 (List.hd sample) in
  let tampered = Bytes.of_string line in
  Bytes.set tampered 4 '9';
  check "a changed byte fails the checksum"
    (match Journal.decode (Bytes.to_string tampered) with Error _ -> true | Ok _ -> false);

  (* 2. replaying the journal rebuilds exactly the same book *)
  let cmds = gen_cmds 3000 11 in
  let path = tmp () in
  let st = match Store.open_ ~sync:false path with Ok s -> s | Error e -> failwith e in
  List.iter (fun c -> ignore (Store.exec st c)) cmds;
  let live = Engine.snapshot (Store.engine st) in
  Store.close st;
  let eng, rep = Journal.recover path in
  check "replay applies every record" (rep.applied = 3000 && rep.torn_tail_bytes = 0);
  check "replayed book equals the live book" (Engine.snapshot eng = live);

  (* 3. a crash at ANY byte offset recovers a consistent prefix *)
  let cmds = gen_cmds 120 3 in
  let data, ends = build_data cmds in
  let snaps = model_snapshots cmds in
  let len = String.length data in
  let p = tmp () in
  let all_ok = ref true and bad = ref (-1) in
  for k = 0 to len do
    write_file p (String.sub data 0 k);
    let eng, rep = Journal.recover p in
    let expected = ref 0 in
    Array.iteri (fun i e -> if e <= k then expected := i) ends;
    let ok =
      rep.applied = !expected
      && rep.valid_bytes = ends.(!expected)
      && rep.torn_tail_bytes = k - ends.(!expected)
      && rep.corrupt_line = None
      && Engine.snapshot eng = snaps.(!expected)
    in
    if (not ok) && !all_ok then (all_ok := false; bad := k)
  done;
  check (Printf.sprintf "crash at each of %d byte offsets recovers a consistent prefix" (len + 1))
    !all_ok;
  if not !all_ok then Printf.printf "      first failure at byte %d\n" !bad;

  (* 4. damage in the middle is refused; damage in the last record is a torn tail *)
  let line_start i = ends.(i) in
  let flip pos =
    let b = Bytes.of_string data in
    Bytes.set b pos (if Bytes.get b pos = 'X' then 'Y' else 'X');
    Bytes.to_string b
  in
  write_file p (flip (line_start 49 + 2));
  let _, rep = Journal.recover p in
  check "corruption mid-file is reported at the right record"
    (rep.corrupt_line = Some 50 && rep.applied = 49);
  check "a corrupt journal is not opened for appending"
    (match Store.open_ ~sync:false p with Error _ -> true | Ok _ -> false);
  write_file p (flip (line_start 119 + 2));
  let _, rep = Journal.recover p in
  check "a damaged final record is treated as a torn tail"
    (rep.corrupt_line = None && rep.applied = 119);

  (* 5. after a crash, reopening repairs the file and carries on *)
  let first = List.filteri (fun i _ -> i < 60) cmds
  and rest = List.filteri (fun i _ -> i >= 60) cmds in
  let p2 = tmp () in
  let st = match Store.open_ ~sync:false p2 with Ok s -> s | Error e -> failwith e in
  List.iter (fun c -> ignore (Store.exec st c)) first;
  Store.close st;
  let oc = open_out_gen [ Open_wronly; Open_append; Open_binary ] 0o644 p2 in
  output_string oc "61|L 999 B 100";  (* unfinished write *)
  close_out oc;
  let st = match Store.open_ ~sync:false p2 with Ok s -> s | Error e -> failwith e in
  check "reopen discards the unfinished write"
    (st.Store.recovered.Journal.applied = 60 && st.Store.recovered.Journal.torn_tail_bytes > 0);
  List.iter (fun c -> ignore (Store.exec st c)) rest;
  Store.close st;
  let eng, rep = Journal.recover p2 in
  check "after recovery new commands continue the sequence"
    (rep.applied = 120 && rep.torn_tail_bytes = 0 && rep.corrupt_line = None);
  check "final state equals an uninterrupted run" (Engine.snapshot eng = snaps.(120));
  List.iter Sys.remove [ path; p; p2 ]
