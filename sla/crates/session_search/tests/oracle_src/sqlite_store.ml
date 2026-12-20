(* Scripted stub of lib/sqlite_store.ml's face used by
   session_search: exec / query / query_one / sql_text /
   error_to_string. Queues of scripted results plus a call log,
   mirroring the SLA SsDb host model exactly (including the
   script-exhausted errors). *)
type t = unit

let make () = ()

type error =
  | Sqlite_error of string
  | Not_found of string
  | Decode_error of string
  | Invalid of string

let error_to_string = function
  | Sqlite_error message -> message
  | Not_found id -> "not found: " ^ id
  | Decode_error message -> message
  | Invalid message -> message

let hex_encode s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c)))
    s;
  Buffer.contents buf

let sql_text s = "CAST(x'" ^ hex_encode s ^ "' AS TEXT)"

let exec_queue : (string list, error) result Queue.t = Queue.create ()
let query_queue : (string option list list, error) result Queue.t =
  Queue.create ()
let one_queue : (string option list option, error) result Queue.t =
  Queue.create ()
let log_rev : string list ref = ref []
let exec_used = ref 0
let exec_total = ref 0
let query_used = ref 0
let query_total = ref 0
let one_used = ref 0
let one_total = ref 0

let reset () =
  Queue.clear exec_queue;
  Queue.clear query_queue;
  Queue.clear one_queue;
  log_rev := [];
  exec_used := 0;
  exec_total := 0;
  query_used := 0;
  query_total := 0;
  one_used := 0;
  one_total := 0

let push_exec result =
  incr exec_total;
  Queue.push result exec_queue

let push_query result =
  incr query_total;
  Queue.push result query_queue

let push_one result =
  incr one_total;
  Queue.push result one_queue

let log_entries () = List.rev !log_rev

let counts () =
  Printf.sprintf "%d/%d,%d/%d,%d/%d" !exec_used !exec_total !query_used
    !query_total !one_used !one_total

let exec () script =
  log_rev := ("exec:" ^ script) :: !log_rev;
  if Queue.is_empty exec_queue then
    Error (Sqlite_error "script exhausted: exec")
  else (
    incr exec_used;
    Queue.pop exec_queue)

let query () columns rest =
  log_rev :=
    ("query:" ^ String.concat "\x1f" columns ^ "\x1e" ^ rest) :: !log_rev;
  if Queue.is_empty query_queue then
    Error (Sqlite_error "script exhausted: query")
  else (
    incr query_used;
    Queue.pop query_queue)

let query_one () columns rest =
  log_rev :=
    ("one:" ^ String.concat "\x1f" columns ^ "\x1e" ^ rest) :: !log_rev;
  if Queue.is_empty one_queue then
    Error (Sqlite_error "script exhausted: query_one")
  else (
    incr one_used;
    Queue.pop one_queue)
