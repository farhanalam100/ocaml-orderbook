(* TCP gateway. Many clients send the text commands of Protocol; the server
   gathers whatever has arrived into one batch, logs the batch and syncs ONCE
   (Store.exec_batch), and only then sends each client its results. A single
   thread and Unix.select: no locks, and a deterministic order of commands.

   Replies, one per line:
     ACK <id>                          order accepted and durable
     TRADE maker=.. taker=.. price=.. qty=..   sent to both sides' owners
     EXPIRED <id> qty=<n>              IOC: unfilled part dropped
     KILLED <id>                       FOK: could not fill completely
     CANCEL <id> ok|unknown
     REJECT <id> duplicate             ids are single-use
     BOOK bid=<p>x<q>|none ask=<p>x<q>|none
     ERROR <message>

   Not here (yet): authentication, so any client may cancel any order. *)

type client = {
  cid : int;
  fd : Unix.file_descr;
  mutable partial : string;  (* bytes of an unfinished last line *)
  lines : string Queue.t;  (* complete lines waiting to be processed *)
  out : Buffer.t;  (* replies not yet written to the socket *)
  mutable eof : bool;  (* peer finished sending: process what is queued, then close *)
  mutable quit : bool;  (* QUIT or protocol abuse: ignore anything further *)
  mutable dead : bool;  (* socket error or slow consumer: drop *)
}

type stats = {
  mutable commands : int;
  mutable batches : int;
  mutable largest_batch : int;
  mutable connections : int;
}

type t = {
  listen : Unix.file_descr;
  port : int;
  store : Store.t;
  max_batch : int;
  mutable clients : client list;
  owners : (int, int) Hashtbl.t;  (* resting order id -> client id, to notify makers *)
  stats : stats;
  mutable next_cid : int;
}

let max_line = 4096  (* longest accepted line, bytes *)
let max_out = 1_048_576  (* replies a client may leave unread before it is dropped *)
let max_queued_lines = 10_000  (* stop reading from a client this far behind *)
let max_clients = 500

let port t = t.port
let stats t = t.stats
let commits t = Store.commits t.store
let engine t = Store.engine t.store

let send c line =
  if not c.dead then begin
    Buffer.add_string c.out line;
    Buffer.add_char c.out '\n';
    if Buffer.length c.out > max_out then c.dead <- true
  end

let flush_client c =
  if (not c.dead) && Buffer.length c.out > 0 then begin
    let data = Buffer.to_bytes c.out in
    let len = Bytes.length data in
    match Unix.write c.fd data 0 len with
    | n ->
        Buffer.clear c.out;
        if n < len then Buffer.add_subbytes c.out data n (len - n)
    | exception Unix.Unix_error ((Unix.EAGAIN | Unix.EWOULDBLOCK | Unix.EINTR), _, _) -> ()
    | exception Unix.Unix_error _ -> c.dead <- true
  end

let read_buf = Bytes.create 65536

let read_client c =
  match Unix.read c.fd read_buf 0 (Bytes.length read_buf) with
  | 0 -> c.eof <- true
  | n ->
      let parts = String.split_on_char '\n' (c.partial ^ Bytes.sub_string read_buf 0 n) in
      let rec go = function
        | [] -> ()
        | [ last ] -> c.partial <- last
        | line :: rest -> Queue.add line c.lines; go rest
      in
      go parts;
      if String.length c.partial > max_line then begin
        send c "ERROR line too long";
        c.partial <- "";
        c.quit <- true
      end
  | exception Unix.Unix_error ((Unix.EAGAIN | Unix.EWOULDBLOCK | Unix.EINTR), _, _) -> ()
  | exception Unix.Unix_error _ -> c.dead <- true

let accept_all t =
  let rec loop n =
    if n < 64 then
      match Unix.accept t.listen with
      | fd, _ ->
          if List.length t.clients >= max_clients then Unix.close fd
          else begin
            Unix.set_nonblock fd;
            (try Unix.setsockopt fd Unix.TCP_NODELAY true with Unix.Unix_error _ -> ());
            t.next_cid <- t.next_cid + 1;
            t.stats.connections <- t.stats.connections + 1;
            t.clients <-
              t.clients
              @ [ { cid = t.next_cid; fd; partial = ""; lines = Queue.create ();
                    out = Buffer.create 256; eof = false; quit = false; dead = false } ]
          end;
          loop (n + 1)
      | exception
          Unix.Unix_error
            ((Unix.EAGAIN | Unix.EWOULDBLOCK | Unix.EINTR | Unix.ECONNABORTED), _, _) -> ()
  in
  loop 0

type item =
  | Cmd of client * Engine.cmd
  | Reply of client * string
  | Book of client

(* Take lines from the clients' queues, one per client per pass (so no client
   can starve the others), until the batch is full or every queue is empty.
   Lines of one client keep their order. *)
let collect t =
  let items = ref [] and ncmds = ref 0 and progress = ref true in
  while !progress && !ncmds < t.max_batch do
    progress := false;
    List.iter
      (fun c ->
        if !ncmds < t.max_batch && (not c.dead) && (not c.quit)
           && not (Queue.is_empty c.lines)
        then begin
          progress := true;
          let line = Queue.pop c.lines in
          match String.uppercase_ascii (String.trim line) with
          | "BOOK" -> items := Book c :: !items
          | "QUIT" -> c.quit <- true
          | _ -> (
              match Protocol.parse_command line with
              | Ok None -> ()
              | Ok (Some cmd) -> items := Cmd (c, cmd) :: !items; incr ncmds
              | Error msg -> items := Reply (c, "ERROR " ^ msg) :: !items)
        end)
      t.clients
  done;
  List.rev !items

let level = function
  | Some (price, q) ->
      Printf.sprintf "%dx%d" price (Queue.fold (fun a (o : Types.order) -> a + o.qty) 0 q)
  | None -> "none"

let book_line t =
  let b = (engine t).Engine.book in
  Printf.sprintf "BOOK bid=%s ask=%s" (level (Book.best_bid b)) (level (Book.best_ask b))

let trade_line (tr : Types.trade) =
  Printf.sprintf "TRADE maker=%d taker=%d price=%d qty=%d" tr.maker_id tr.taker_id tr.price tr.qty

let find_client t cid = List.find_opt (fun c -> c.cid = cid) t.clients

let respond t c cmd (o : Engine.outcome) =
  let id = Engine.cmd_id cmd in
  match o.status with
  | Engine.Duplicate_id -> send c (Printf.sprintf "REJECT %d duplicate" id)
  | Cancel_ok -> send c (Printf.sprintf "CANCEL %d ok" id)
  | Cancel_unknown -> send c (Printf.sprintf "CANCEL %d unknown" id)
  | Ok | Expired _ | Killed ->
      send c (Printf.sprintf "ACK %d" id);
      (match cmd with Engine.Limit _ -> Hashtbl.replace t.owners id c.cid | _ -> ());
      List.iter
        (fun (tr : Types.trade) ->
          let line = trade_line tr in
          send c line;
          match Hashtbl.find_opt t.owners tr.maker_id with
          | Some mcid when mcid <> c.cid -> (
              match find_client t mcid with Some m -> send m line | None -> ())
          | _ -> ())
        o.trades;
      (match o.status with
       | Expired q -> send c (Printf.sprintf "EXPIRED %d qty=%d" id q)
       | Killed -> send c (Printf.sprintf "KILLED %d" id)
       | _ -> ())

(* One batch: log it and sync ONCE, then apply and reply command by command in
   the order collected, so every reply (and every BOOK) reflects exactly the
   commands before it. Nothing is applied or acknowledged before the sync. *)
let process t =
  let items = collect t in
  let cmds = List.filter_map (function Cmd (_, cmd) -> Some cmd | _ -> None) items in
  let n = List.length cmds in
  Store.log_batch t.store cmds;
  if n > 0 then begin
    t.stats.commands <- t.stats.commands + n;
    t.stats.batches <- t.stats.batches + 1;
    if n > t.stats.largest_batch then t.stats.largest_batch <- n
  end;
  List.iter
    (function
      | Reply (c, line) -> send c line
      | Book c -> send c (book_line t)
      | Cmd (c, cmd) -> respond t c cmd (Store.apply t.store cmd))
    items

let reap t =
  let keep c =
    let finished = c.quit || (c.eof && Queue.is_empty c.lines) in
    if c.dead || (finished && Buffer.length c.out = 0) then begin
      (try Unix.close c.fd with Unix.Unix_error _ -> ());
      false
    end
    else true
  in
  t.clients <- List.filter keep t.clients

(* One pass of the event loop. [timeout] is how long to wait for activity
   (0.0 = do not wait); it does not wait at all while lines are still queued. *)
let step t ~timeout =
  let live c = not c.dead in
  let readable =
    List.filter
      (fun c ->
        live c && (not c.eof) && (not c.quit) && Queue.length c.lines < max_queued_lines)
      t.clients
  in
  let writable = List.filter (fun c -> live c && Buffer.length c.out > 0) t.clients in
  let backlog =
    List.exists (fun c -> live c && (not c.quit) && not (Queue.is_empty c.lines)) t.clients
  in
  let timeout = if backlog then 0.0 else timeout in
  let r, _, _ =
    try
      Unix.select
        (t.listen :: List.map (fun c -> c.fd) readable)
        (List.map (fun c -> c.fd) writable)
        [] timeout
    with Unix.Unix_error (Unix.EINTR, _, _) -> ([], [], [])
  in
  if List.mem t.listen r then accept_all t;
  List.iter (fun c -> if List.mem c.fd r then read_client c) readable;
  process t;
  List.iter flush_client t.clients;
  reap t

let run t ~stop =
  while not !stop do
    step t ~timeout:0.5
  done

let create ?(sync = true) ?(max_batch = 1024) ?(host = "127.0.0.1") ~port ~journal () =
  match Store.open_ ~sync journal with
  | Error e -> Error e
  | Ok store -> (
      let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
      let fail msg = Unix.close fd; Store.close store; Error msg in
      try
        Unix.setsockopt fd Unix.SO_REUSEADDR true;
        Unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_of_string host, port));
        Unix.listen fd 128;
        Unix.set_nonblock fd;
        let port = match Unix.getsockname fd with Unix.ADDR_INET (_, p) -> p | _ -> port in
        Ok
          { listen = fd; port; store; max_batch; clients = []; owners = Hashtbl.create 4096;
            stats = { commands = 0; batches = 0; largest_batch = 0; connections = 0 };
            next_cid = 0 }
      with
      | Unix.Unix_error (e, _, _) ->
          fail (Printf.sprintf "cannot listen on %s:%d: %s" host port (Unix.error_message e))
      | Failure _ -> fail (Printf.sprintf "bad address: %s" host))

let close t =
  List.iter flush_client t.clients;
  List.iter (fun c -> try Unix.close c.fd with Unix.Unix_error _ -> ()) t.clients;
  (try Unix.close t.listen with Unix.Unix_error _ -> ());
  Store.close t.store
