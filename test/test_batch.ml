open Orderbook

let check name ok =
  if ok then Printf.printf "PASS  %s\n" name
  else (Printf.printf "FAIL  %s\n" name; exit 1)

(* Same mixed workload idea as test_journal: every command type, duplicate ids,
   cancels of unknown ids. *)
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

(* split a list into consecutive chunks of random size 1..max *)
let chunks max_size l =
  let rec go acc cur n = function
    | [] -> List.rev (if cur = [] then acc else List.rev cur :: acc)
    | x :: rest ->
        let cur = x :: cur and n = n + 1 in
        if n >= 1 + Random.int max_size then go (List.rev cur :: acc) [] 0 rest
        else go acc cur n rest
  in
  go [] [] 0 l

let () =
  let cmds = gen_cmds 4000 21 in

  (* the reference: one command at a time, no journal *)
  let model = Engine.create () in
  let want = List.map (Engine.apply model) cmds in

  (* the same commands in random-sized batches through the journal *)
  let path = Filename.temp_file "orderbook" ".journal" in
  let st = match Store.open_ ~sync:false path with Ok s -> s | Error e -> failwith e in
  let got = ref [] and total = ref 0 and always_durable = ref true in
  Random.init 5;
  List.iter
    (fun batch ->
      let outcomes = Store.exec_batch st batch in
      if List.length outcomes <> List.length batch then always_durable := false;
      got := List.rev_append outcomes !got;
      total := !total + List.length batch;
      (* the batch must already be readable from the file, with the store still open *)
      let _, rep = Journal.recover path in
      if rep.Journal.applied <> !total || rep.Journal.torn_tail_bytes <> 0 then
        always_durable := false)
    (chunks 50 cmds);
  let got = List.rev !got in
  check "batched results equal one-at-a-time results" (got = want);
  check "every batch is fully in the journal when exec_batch returns" !always_durable;
  check "batched and sequential engines end in the same state"
    (Engine.snapshot (Store.engine st) = Engine.snapshot model);
  check "an empty batch does nothing" (Store.exec_batch st [] = []);
  Store.close st;

  (* recovery from a journal written in batches *)
  let eng, rep = Journal.recover path in
  check "recovery replays every batched record"
    (rep.Journal.applied = 4000 && rep.Journal.torn_tail_bytes = 0
     && rep.Journal.corrupt_line = None);
  check "recovered book equals the sequential book" (Engine.snapshot eng = Engine.snapshot model);

  (* mixing single and batched commands keeps the sequence numbers consecutive *)
  let path2 = Filename.temp_file "orderbook" ".journal" in
  let st = match Store.open_ ~sync:false path2 with Ok s -> s | Error e -> failwith e in
  let a, rest = (List.filteri (fun i _ -> i < 10) cmds, List.filteri (fun i _ -> i >= 10) cmds) in
  List.iter (fun c -> ignore (Store.exec st c)) a;
  ignore (Store.exec_batch st (List.filteri (fun i _ -> i < 20) rest));
  Store.close st;
  let _, rep = Journal.recover path2 in
  check "single and batched commands share one consecutive sequence"
    (rep.Journal.applied = 30 && rep.Journal.corrupt_line = None);
  List.iter Sys.remove [ path; path2 ]
