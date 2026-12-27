(* An engine whose every command is logged before it is applied (write-ahead).
   If the process dies, [open_] rebuilds the same state from the log.

   Guarantee: a command whose [exec] returned is in the log. A command that was
   logged but whose result was never shown to the caller is also replayed, so
   after a crash a client that did not get an answer must check before retrying
   (a retry with the same id is rejected as a duplicate). *)

type t = {
  engine : Engine.t;
  writer : Journal.writer;
  recovered : Journal.report;
}

let open_ ?(sync = true) path =
  let engine, rep = Journal.recover path in
  match rep.corrupt_line with
  | Some n ->
      Error
        (Printf.sprintf
           "journal %s is corrupt at record %d; refusing to append (%d bytes follow the last good record)"
           path n rep.torn_tail_bytes)
  | None ->
      if rep.torn_tail_bytes > 0 then Unix.truncate path rep.valid_bytes;
      let writer = Journal.open_writer ~sync path ~next_seq:(rep.applied + 1) in
      Ok { engine; writer; recovered = rep }

let engine t = t.engine

(* How many times the journal has been committed (one fsync each when sync is on). *)
let commits t = t.writer.Journal.commits

let exec t cmd =
  Journal.append t.writer cmd;
  Engine.apply t.engine cmd

(* Group commit, step 1: log every command of the batch and make the whole
   batch durable with a single sync. Nothing is applied yet. *)
let log_batch t cmds =
  match cmds with
  | [] -> ()
  | _ ->
      List.iter (Journal.append_nosync t.writer) cmds;
      Journal.commit t.writer

(* Step 2: apply one command that [log_batch] has already made durable. *)
let apply t cmd = Engine.apply t.engine cmd

(* Both steps for a batch: results are returned only after the batch is durable,
   but the cost of the sync is shared by the whole batch. *)
let exec_batch t cmds =
  log_batch t cmds;
  List.rev (List.fold_left (fun acc c -> apply t c :: acc) [] cmds)

let close t = Journal.close t.writer
