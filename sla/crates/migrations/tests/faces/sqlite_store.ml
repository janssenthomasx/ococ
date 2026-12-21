(* Scripted Sqlite_store face: the surface lib/migrations.ml
   uses (exec, query, query_one, sql_text, Sqlite_error, t),
   driven by script tables the harness installs. exec logs
   the script and fails per the failure script (first match,
   exact or prefix); query answers from the script keyed by
   (columns, rest), serving responses in call order with the
   last repeating; an unscripted query is a scripted error.
   sql_text is the real CAST(x'<hex>' AS TEXT) encoding.
   Mirrors the MigHost sqlite face of the SLA port. *)

type error =
  | Sqlite_error of string
  | Not_found of string
  | Decode_error of string
  | Invalid of string

type t = unit

let create () = ()

let hex_encode s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c)))
    s;
  Buffer.contents buf

let sql_text s = "CAST(x'" ^ hex_encode s ^ "' AS TEXT)"

let exec_log : string list ref = ref []
let query_log : string list ref = ref []
let exec_fails : (bool * string * string) list ref = ref []

type resp = { err : string option; rows : string option list list }

type qscript = {
  cols : string;
  rest : string;
  resps : resp list;
  calls : int ref;
}

let queries : qscript list ref = ref []

let reset () =
  exec_log := [];
  query_log := [];
  exec_fails := [];
  queries := []

let script_exec_fail prefix key err =
  exec_fails := !exec_fails @ [ (prefix, key, err) ]

let cols_key columns = String.concat "\x01" columns

let script_query columns rest resps =
  queries :=
    !queries @ [ { cols = cols_key columns; rest; resps; calls = ref 0 } ]

let exec () script =
  exec_log := !exec_log @ [ script ];
  let hit =
    List.find_opt
      (fun (prefix, key, _) ->
        if prefix then
          String.length script >= String.length key
          && String.sub script 0 (String.length key) = key
        else script = key)
      !exec_fails
  in
  match hit with
  | Some (_, _, err) -> Error (Sqlite_error err)
  | None -> Ok []

let query () columns rest =
  let key = cols_key columns in
  let logline = "q|" ^ key ^ "|" ^ rest in
  match
    List.find_opt (fun q -> q.cols = key && q.rest = rest) !queries
  with
  | None ->
      query_log := !query_log @ [ logline ^ "|miss" ];
      Error (Sqlite_error "unscripted query")
  | Some q ->
      let calls = !(q.calls) in
      q.calls := calls + 1;
      let n = List.length q.resps in
      let idx = if calls >= n then n - 1 else calls in
      let resp = List.nth q.resps idx in
      (match resp.err with
       | Some err ->
           query_log := !query_log @ [ logline ^ "|err:" ^ err ];
           Error (Sqlite_error err)
       | None ->
           query_log :=
             !query_log
             @ [ logline ^ "|rows:" ^ string_of_int (List.length resp.rows) ];
           Ok resp.rows)

let query_one () columns rest =
  match query () columns rest with
  | Error e -> Error e
  | Ok (row :: _) -> Ok (Some row)
  | Ok [] -> Ok None
