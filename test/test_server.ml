open Orderbook

let check name ok =
  if ok then Printf.printf "PASS  %s\n%!" name
  else (Printf.printf "FAIL  %s\n%!" name; exit 1)

let fresh_journal () =
  let p = Filename.temp_file "orderbook" ".journal" in
  Sys.remove p;
  p

let connect srv =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, Server.port srv));
  fd

let send fd s =
  let b = Bytes.of_string s in
  let rec go off =
    if off < Bytes.length b then go (off + Unix.write fd b off (Bytes.length b - off))
  in
  go 0

let settle srv = for _ = 1 to 6 do Server.step srv ~timeout:0.01 done

(* everything the server has sent to this client so far, split into lines *)
let drain fd =
  let buf = Bytes.create 65536 and acc = Buffer.create 256 in
  let rec go () =
    match Unix.select [ fd ] [] [] 0.05 with
    | [], _, _ -> ()
    | _ -> (
        match Unix.read fd buf 0 65536 with
        | 0 -> ()
        | n -> Buffer.add_subbytes acc buf 0 n; go ()
        | exception Unix.Unix_error _ -> ())
  in
  go ();
  String.split_on_char '\n' (Buffer.contents acc) |> List.filter (fun l -> l <> "")

(* true once the server has closed this connection *)
let closed_by_server fd =
  match Unix.select [ fd ] [] [] 0.1 with
  | [], _, _ -> false
  | _ -> ( match Unix.read fd (Bytes.create 16) 0 16 with 0 -> true | _ -> false
           | exception Unix.Unix_error _ -> true)

let with_server ?max_batch f =
  let path = fresh_journal () in
  let srv =
    match Server.create ~sync:false ?max_batch ~port:0 ~journal:path () with
    | Ok s -> s
    | Error e -> failwith e
  in
  f srv path;
  Server.close srv;
  try Sys.remove path with Sys_error _ -> ()

let () =
  (* 1. a trade: both sides are told, an uninvolved client hears nothing *)
  with_server (fun srv _ ->
      let a = connect srv in settle srv;
      let b = connect srv in settle srv;
      let c = connect srv in settle srv;
      send a "LIMIT 1 SELL 100 5\n";
      send b "LIMIT 2 BUY 101 3\n";
      settle srv;
      check "taker gets ACK then TRADE"
        (drain b = [ "ACK 2"; "TRADE maker=1 taker=2 price=100 qty=3" ]);
      check "maker gets ACK then the TRADE on its resting order"
        (drain a = [ "ACK 1"; "TRADE maker=1 taker=2 price=100 qty=3" ]);
      check "an uninvolved client hears nothing" (drain c = []);

      (* 2. protocol replies *)
      send a "LIMIT 1 BUY 99 1\n";
      settle srv;
      check "duplicate id is rejected" (drain a = [ "REJECT 1 duplicate" ]);
      send a "HELLO WORLD\nLIMIT 3 BUY 99 2\n";
      settle srv;
      check "garbage gets an ERROR and the connection keeps working"
        (drain a = [ "ERROR cannot parse line"; "ACK 3" ]);
      send a "BOOK\n";
      settle srv;
      check "BOOK shows both sides" (drain a = [ "BOOK bid=99x2 ask=100x2" ]);
      send a "IOC 4 BUY 100 5\nFOK 5 SELL 99 9\nCANCEL 3\nCANCEL 77\n";
      settle srv;
      check "IOC, FOK and cancel replies"
        (drain a
         = [ "ACK 4"; "TRADE maker=1 taker=4 price=100 qty=2"; "EXPIRED 4 qty=3";
             "ACK 5"; "KILLED 5"; "CANCEL 3 ok"; "CANCEL 77 unknown" ]);
      List.iter Unix.close [ a; b; c ]);

  (* 3. a line split across two TCP segments is reassembled *)
  with_server (fun srv _ ->
      let a = connect srv in settle srv;
      send a "LIMIT 5 BUY 9";
      settle srv;
      check "half a line produces no reply yet" (drain a = []);
      send a "9 2\n";
      settle srv;
      check "the rest of the line completes the command" (drain a = [ "ACK 5" ]);
      Unix.close a);

  (* 4. clients that arrive together share ONE journal sync *)
  with_server (fun srv path ->
      let clients = List.init 10 (fun _ -> let c = connect srv in settle srv; c) in
      let before = Server.commits srv in
      List.iteri
        (fun k c ->
          for i = 1 to 5 do
            send c (Printf.sprintf "LIMIT %d BUY 90 1\n" ((k * 10) + i))
          done)
        clients;
      settle srv;
      let acks = List.fold_left (fun n c -> n + List.length (drain c)) 0 clients in
      check "all 50 orders from 10 clients are acknowledged" (acks = 50);
      check "50 commands from 10 clients cost ONE journal sync"
        (Server.commits srv - before = 1 && (Server.stats srv).Server.largest_batch = 50);
      let _, rep = Journal.recover path in
      check "every acknowledged order is already in the journal" (rep.Journal.applied = 50);
      List.iter Unix.close clients);

  (* 5. max batch is respected and nothing is lost *)
  with_server ~max_batch:30 (fun srv _ ->
      let a = connect srv in settle srv;
      let before = Server.commits srv in
      let b = Buffer.create 4096 in
      for i = 1 to 100 do Buffer.add_string b (Printf.sprintf "LIMIT %d BUY 90 1\n" i) done;
      send a (Buffer.contents b);
      settle srv;
      let acks = drain a in
      check "100 pipelined commands get 100 ACKs in order"
        (acks = List.init 100 (fun i -> Printf.sprintf "ACK %d" (i + 1)));
      check "a batch never exceeds the maximum"
        ((Server.stats srv).Server.largest_batch = 30 && Server.commits srv - before = 4);
      Unix.close a);

  (* 5b. the cap also holds when MANY clients send at once, and nobody starves *)
  with_server ~max_batch:5 (fun srv _ ->
      let clients = List.init 12 (fun _ -> let c = connect srv in settle srv; c) in
      List.iteri (fun k c -> send c (Printf.sprintf "LIMIT %d BUY 90 1\n" (k + 1))) clients;
      settle srv;
      check "12 clients with a cap of 5: no batch larger than 5"
        ((Server.stats srv).Server.largest_batch = 5);
      check "every client is still answered"
        (List.for_all2 (fun k c -> drain c = [ Printf.sprintf "ACK %d" (k + 1) ])
           (List.init 12 Fun.id) clients);
      List.iter Unix.close clients);

  (* 6. the sender finishing early (EOF) does not lose queued commands; a small
     batch cap makes sure some are still queued when the EOF is noticed *)
  with_server ~max_batch:2 (fun srv _ ->
      let a = connect srv in settle srv;
      send a "LIMIT 1 BUY 90 1\nLIMIT 2 BUY 90 1\nLIMIT 3 BUY 90 1\n";
      Unix.shutdown a Unix.SHUTDOWN_SEND;
      settle srv;
      check "commands sent before closing are still processed and answered"
        (drain a = [ "ACK 1"; "ACK 2"; "ACK 3" ]);
      check "the server then closes the connection" (closed_by_server a);
      Unix.close a);

  (* 7. QUIT, oversized lines, and a vanishing client *)
  with_server (fun srv _ ->
      let a = connect srv in settle srv;
      send a "LIMIT 1 SELL 100 5\nQUIT\nLIMIT 2 SELL 100 5\n";
      settle srv;
      check "QUIT closes after answering earlier commands" (drain a = [ "ACK 1" ]);
      check "commands after QUIT are ignored"
        (let _, asks, seen = Engine.snapshot (Server.engine srv) in
         asks = [ (100, [ (1, 5) ]) ] && seen = 1);
      Unix.close a;
      let b = connect srv in settle srv;
      send b (String.make 5000 'x');
      settle srv;
      check "an oversized line is refused" (drain b = [ "ERROR line too long" ]);
      Unix.close b;
      let m = connect srv in settle srv;
      send m "LIMIT 10 SELL 99 3\n";
      settle srv;
      ignore (drain m);
      Unix.close m;
      settle srv;
      let t = connect srv in settle srv;
      send t "LIMIT 11 BUY 100 2\n";
      settle srv;
      check "a resting order survives its owner disconnecting; the server keeps serving"
        (drain t = [ "ACK 11"; "TRADE maker=10 taker=11 price=99 qty=2" ]);
      Unix.close t);

  (* 8. restart: the journal brings the book back, ids stay single-use *)
  let path = fresh_journal () in
  let make () =
    match Server.create ~sync:false ~port:0 ~journal:path () with
    | Ok s -> s
    | Error e -> failwith e
  in
  let srv = make () in
  let a = connect srv in settle srv;
  send a "LIMIT 1 SELL 100 5\nLIMIT 2 BUY 90 4\n";
  settle srv;
  ignore (drain a);
  Unix.close a;
  Server.close srv;
  let srv = make () in
  let a = connect srv in settle srv;
  send a "BOOK\nLIMIT 1 SELL 101 1\nCANCEL 1\nBOOK\n";
  settle srv;
  check "after a restart the book, the used ids and cancels all work"
    (drain a
     = [ "BOOK bid=90x4 ask=100x5"; "REJECT 1 duplicate"; "CANCEL 1 ok"; "BOOK bid=90x4 ask=none" ]);
  Unix.close a;
  Server.close srv;
  (try Sys.remove path with Sys_error _ -> ())
