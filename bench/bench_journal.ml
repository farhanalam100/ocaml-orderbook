(* What does durability cost? The same command stream is run three ways:
   1. engine only (no journal)
   2. journal, each record flushed to the operating system (survives kill -9)
   3. journal, each record also fsync'ed (the default; needed for power loss) *)
open Orderbook

let now () = Mtime_clock.now_ns ()
let ns a b = Int64.to_int (Int64.sub b a)

(* Same mix every time: mostly limit orders, some IOC/market, 20% cancels of
   recent ids (which mostly still rest). *)
let gen n =
  Random.init 7;
  let next = ref 0 in
  Array.init n (fun _ ->
      let side = if Random.bool () then Types.Buy else Types.Sell in
      let price = 95 + Random.int 11 and qty = 1 + Random.int 10 in
      if !next > 20 && Random.int 5 = 0 then Engine.Cancel { id = !next - Random.int 20 }
      else begin
        incr next;
        let id = !next in
        match Random.int 10 with
        | 0 -> Engine.Ioc { id; side; price; qty }
        | 1 -> Engine.Market { id; side; qty }
        | _ -> Engine.Limit { id; side; price; qty }
      end)

let run name ~max_ops ~max_seconds exec cmds =
  let n = min max_ops (Array.length cmds) in
  let lat = Array.make n 0 in
  let t0 = now () in
  let done_ = ref 0 in
  (try
     for i = 0 to n - 1 do
       let s = now () in
       ignore (exec cmds.(i));
       lat.(i) <- ns s (now ());
       done_ := i + 1;
       if i land 63 = 0 && float_of_int (ns t0 (now ())) /. 1e9 > max_seconds then raise Exit
     done
   with Exit -> ());
  let total_s = float_of_int (ns t0 (now ())) /. 1e9 in
  let m = !done_ in
  let l = Array.sub lat 0 m in
  Array.sort compare l;
  let pct p = l.(min (m - 1) (int_of_float (p *. float_of_int m))) in
  Printf.printf "%-22s ops=%-7d %9.0f ops/s   p50 %8d ns  p99 %9d ns  p99.9 %10d ns  max %11d ns\n%!"
    name m (float_of_int m /. total_s) (pct 0.50) (pct 0.99) (pct 0.999) l.(m - 1)

let file_size p = (Unix.stat p).Unix.st_size

let with_store ~sync f =
  let path = Filename.temp_file "orderbook-bench" ".journal" in
  Sys.remove path;
  let s = match Store.open_ ~sync path with Ok s -> s | Error e -> failwith e in
  f s;
  Store.close s;
  let size = file_size path in
  Sys.remove path;
  size

let () =
  let cmds = gen 300_000 in
  let e = Engine.create () in
  run "no journal" ~max_ops:300_000 ~max_seconds:60. (Engine.apply e) cmds;
  let size =
    with_store ~sync:false (fun s ->
        run "journal, flush only" ~max_ops:300_000 ~max_seconds:60. (Store.exec s) cmds)
  in
  Printf.printf "  (journal file: %d bytes)\n%!" size;
  let size =
    with_store ~sync:true (fun s ->
        run "journal + fsync each" ~max_ops:20_000 ~max_seconds:15. (Store.exec s) cmds)
  in
  Printf.printf "  (journal file: %d bytes)\n" size
