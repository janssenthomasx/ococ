(* Oracle stub for Sqlite_store: scripted host face mirroring
   the SLA port's SmDbHost. Every exec script is logged
   verbatim; queries log as "QUERY[_ONE] <cols> <rest>" (the
   marker format the SLA port appends to db_scripts).
   sql_text/sql_text_opt copied from lib/sqlite_store.ml.
   Results pop from the queues; an empty queue answers
   Ok () / Ok None / Ok []. *)

type t = {
  log : string list ref;
  mutable exec_queue : (unit, string) result list;
  mutable query_one_queue : (string option list option, string) result list;
  mutable query_queue : (string option list list, string) result list;
}

let make () =
  {
    log = ref [];
    exec_queue = [];
    query_one_queue = [];
    query_queue = [];
  }

let hex_encode s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c)))
    s;
  Buffer.contents buf

let sql_text s = "CAST(x'" ^ hex_encode s ^ "' AS TEXT)"
let sql_text_opt = function None -> "NULL" | Some s -> sql_text s

let exec store script =
  store.log := !(store.log) @ [ script ];
  match store.exec_queue with
  | result :: rest ->
      store.exec_queue <- rest;
      result
  | [] -> Ok ()

let query store columns rest =
  store.log :=
    !(store.log) @ [ "QUERY " ^ String.concat "," columns ^ " " ^ rest ];
  match store.query_queue with
  | result :: rest ->
      store.query_queue <- rest;
      result
  | [] -> Ok []

let query_one store columns rest =
  store.log :=
    !(store.log) @ [ "QUERY_ONE " ^ String.concat "," columns ^ " " ^ rest ];
  match store.query_one_queue with
  | result :: rest ->
      store.query_one_queue <- rest;
      result
  | [] -> Ok None
