(* The text protocol shared by the command-line program and the TCP server. *)

let side_of_string = function
  | "BUY" -> Some Types.Buy
  | "SELL" -> Some Types.Sell
  | _ -> None

(* Turn one line into a command: Ok None for blanks and comments. *)
let parse_command line =
  let words =
    String.split_on_char ' ' (String.trim line) |> List.filter (fun s -> s <> "")
  in
  match words with
  | [] -> Ok None
  | w :: _ when w.[0] = '#' -> Ok None
  | [ ((("LIMIT" | "IOC" | "FOK") as cmd)); id; side; price; qty ] -> (
      match
        (int_of_string_opt id, side_of_string side,
         int_of_string_opt price, int_of_string_opt qty)
      with
      | Some id, Some side, Some price, Some qty when price > 0 && qty > 0 ->
          Ok
            (Some
               (match cmd with
                | "LIMIT" -> Engine.Limit { id; side; price; qty }
                | "IOC" -> Engine.Ioc { id; side; price; qty }
                | _ -> Engine.Fok { id; side; price; qty }))
      | _ -> Error ("bad " ^ cmd ^ " order"))
  | [ "MARKET"; id; side; qty ] -> (
      match (int_of_string_opt id, side_of_string side, int_of_string_opt qty) with
      | Some id, Some side, Some qty when qty > 0 ->
          Ok (Some (Engine.Market { id; side; qty }))
      | _ -> Error "bad MARKET order")
  | [ "CANCEL"; id ] -> (
      match int_of_string_opt id with
      | Some id -> Ok (Some (Engine.Cancel { id }))
      | None -> Error "bad CANCEL")
  | _ -> Error "cannot parse line"
