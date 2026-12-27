open Orderbook

let usage () =
  prerr_endline
    "usage: orderbook-server --journal FILE [--port N] [--host ADDR] [--max-batch N] [--no-sync]\n\
     \  default host is 127.0.0.1; there is no authentication, so do not expose it";
  exit 2

let () =
  let port = ref 7777 and host = ref "127.0.0.1" and journal = ref None in
  let max_batch = ref 1024 and sync = ref true in
  let rec parse = function
    | [] -> ()
    | "--port" :: p :: rest -> (
        match int_of_string_opt p with
        | Some p when p >= 0 && p < 65536 -> port := p; parse rest
        | _ -> usage ())
    | "--host" :: h :: rest -> host := h; parse rest
    | "--journal" :: j :: rest -> journal := Some j; parse rest
    | "--max-batch" :: n :: rest -> (
        match int_of_string_opt n with
        | Some n when n >= 1 -> max_batch := n; parse rest
        | _ -> usage ())
    | "--no-sync" :: rest -> sync := false; parse rest
    | _ -> usage ()
  in
  parse (List.tl (Array.to_list Sys.argv));
  let journal = match !journal with Some j -> j | None -> usage () in
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let stop = ref false in
  let on_signal = Sys.Signal_handle (fun _ -> stop := true) in
  Sys.set_signal Sys.sigint on_signal;
  Sys.set_signal Sys.sigterm on_signal;
  match Server.create ~sync:!sync ~max_batch:!max_batch ~host:!host ~port:!port ~journal () with
  | Error msg -> prerr_endline ("error: " ^ msg); exit 1
  | Ok srv ->
      Printf.eprintf "listening on %s:%d (journal %s, max batch %d, fsync %s)\n%!" !host
        (Server.port srv) journal !max_batch (if !sync then "on" else "off");
      Server.run srv ~stop;
      let s = Server.stats srv in
      Printf.eprintf
        "shutting down: %d commands in %d batches (%d syncs, average batch %.1f, largest %d), %d connections\n%!"
        s.Server.commands s.Server.batches (Server.commits srv)
        (if s.Server.batches = 0 then 0. else float_of_int s.Server.commands /. float_of_int s.Server.batches)
        s.Server.largest_batch s.Server.connections;
      Server.close srv
