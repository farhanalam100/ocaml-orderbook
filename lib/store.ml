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

let exec t cmd =
  Journal.append t.writer cmd;
  Engine.apply t.engine cmd

let close t = Journal.close t.writer
