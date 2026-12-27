(* Load generator for orderbook-server. Opens several client connections, each
   sending limit orders with a window of unacknowledged orders in flight, and
   measures how long each order takes to be acknowledged (ACK means durable).

   usage: loadgen [--host H] [--port N] [--clients C] [--orders N] [--window W]
   N is per client (at most 100000). Needs only the unix library. *)

let now () = Unix.gettimeofday ()

type conn = {
  fd : Unix.file_descr;
  base : int;  (* ids are base + i; unique across runs, ids are single-use *)
  sent_at : float array;
  mutable sent : int;
  mutable acked : int;
  mutable partial : string;
  lat : float array;  (* seconds from send to ACK, per order *)
  mutable other : int;  (* error / reject lines *)
}

let () =
  let host = ref "127.0.0.1" and port = ref 7777 in
  let clients = ref 8 and orders = ref 20_000 and window = ref 64 in
  let rec parse = function
    | [] -> ()
    | "--host" :: h :: r -> host := h; parse r
    | "--port" :: p :: r -> port := int_of_string p; parse r
    | "--clients" :: n :: r -> clients := int_of_string n; parse r
    | "--orders" :: n :: r -> orders := int_of_string n; parse r
    | "--window" :: n :: r -> window := int_of_string n; parse r
    | _ ->
        prerr_endline "usage: loadgen [--host H] [--port N] [--clients C] [--orders N] [--window W]";
        exit 2
  in
  parse (List.tl (Array.to_list Sys.argv));
  if !orders > 100_000 || !orders < 1 || !clients < 1 || !window < 1 then (
    prerr_endline "orders must be 1..100000 per client; clients and window at least 1";
    exit 2);
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let salt = int_of_float (now ()) in
  let conns =
    Array.init !clients (fun k ->
        let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
        Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_of_string !host, !port));
        Unix.setsockopt fd Unix.TCP_NODELAY true;
        { fd; base = (salt * 1_000_000) + (k * 100_000); sent_at = Array.make !orders 0.;
          sent = 0; acked = 0; partial = ""; lat = Array.make !orders 0.; other = 0 })
  in
  let rng = Random.State.make [| 42 |] in
  let write_all fd s =
    let b = Bytes.of_string s in
    let rec go off =
      if off < Bytes.length b then go (off + Unix.write fd b off (Bytes.length b - off))
    in
    go 0
  in
  let top_up c =
    let b = Buffer.create 1024 in
    let t = now () in
    while c.sent < !orders && c.sent - c.acked < !window do
      let side = if Random.State.bool rng then "BUY" else "SELL" in
      let price = 95 + Random.State.int rng 11 and qty = 1 + Random.State.int rng 10 in
      Buffer.add_string b (Printf.sprintf "LIMIT %d %s %d %d\n" (c.base + c.sent) side price qty);
      c.sent_at.(c.sent) <- t;
      c.sent <- c.sent + 1
    done;
    if Buffer.length b > 0 then write_all c.fd (Buffer.contents b)
  in
  let on_line c line =
    if String.length line >= 4 && String.sub line 0 4 = "ACK " then begin
      let id = int_of_string (String.sub line 4 (String.length line - 4)) in
      let i = id - c.base in
      if i >= 0 && i < !orders then begin
        c.lat.(i) <- now () -. c.sent_at.(i);
        c.acked <- c.acked + 1
      end
    end
    else if String.length line >= 5 && String.sub line 0 5 = "TRADE" then ()
    else c.other <- c.other + 1
  in
  let buf = Bytes.create 65536 in
  let t0 = now () in
  let last_progress = ref t0 in
  let total () = Array.fold_left (fun n c -> n + c.acked) 0 conns in
  let target = !clients * !orders in
  Array.iter top_up conns;
  while total () < target do
    let r, _, _ = Unix.select (Array.to_list (Array.map (fun c -> c.fd) conns)) [] [] 1.0 in
    let before = total () in
    List.iter
      (fun fd ->
        let c = List.find (fun c -> c.fd = fd) (Array.to_list conns) in
        match Unix.read fd buf 0 (Bytes.length buf) with
        | 0 -> prerr_endline "server closed a connection"; exit 1
        | n ->
            let parts = String.split_on_char '\n' (c.partial ^ Bytes.sub_string buf 0 n) in
            let rec go = function
              | [] -> ()
              | [ last ] -> c.partial <- last
              | line :: rest -> on_line c line; go rest
            in
            go parts)
      r;
    Array.iter top_up conns;
    if total () > before then last_progress := now ();
    if now () -. !last_progress > 10. then (prerr_endline "no progress for 10 s, giving up"; exit 1)
  done;
  let elapsed = now () -. t0 in
  let all = Array.concat (Array.to_list (Array.map (fun c -> c.lat) conns)) in
  Array.sort compare all;
  let n = Array.length all in
  let pct p = all.(min (n - 1) (int_of_float (p *. float_of_int n))) *. 1e6 in
  let others = Array.fold_left (fun a c -> a + c.other) 0 conns in
  Printf.printf "clients=%d orders/client=%d window=%d\n" !clients !orders !window;
  Printf.printf "%d orders acknowledged in %.2f s = %.0f orders/s%s\n" target elapsed
    (float_of_int target /. elapsed)
    (if others > 0 then Printf.sprintf "  (%d error/reject lines!)" others else "");
  Printf.printf "ack latency (send to durable ACK): p50 %.0f us  p99 %.0f us  p99.9 %.0f us  max %.0f us\n"
    (pct 0.50) (pct 0.99) (pct 0.999) (pct 1.0)
