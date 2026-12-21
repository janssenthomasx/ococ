(* AK2 cli differential script tables (oracle side).

   The oracle driver resets these tables per case and fills them
   from the case script; oracle stubs consult them for every
   host effect (clock, ids, env, fs roots, http, subprocess,
   terminal). The SLA harness mirrors the same tables in
   CliState and the same case scripts, so both sides observe
   identical host behavior. Observable host events append
   canonical lines to [log]; drivers drain it after each case. *)

let clock = ref 1700000000000L
let rand_counter = ref 0
let id_counter = ref 0

let tick () =
  let v = !clock in
  clock := Int64.add v 1000L;
  v

let now_ms () = tick ()

let rand_int bound =
  let v = !rand_counter in
  incr rand_counter;
  (v * 37 + 11) mod bound

let next_id prefix =
  incr id_counter;
  Printf.sprintf "%s%06d" prefix !id_counter

(* canonical observable-event log *)
let log_lines : string list ref = ref []

let log line = log_lines := !log_lines @ [ line ]

let drain_log () =
  let out = !log_lines in
  log_lines := [];
  out

(* env script: driver putenv's these; absent keys are putenv "" *)
let env_table : (string * string) list ref = ref []

let set_env pairs =
  env_table := pairs;
  List.iter (fun (k, v) -> Unix.putenv k v) pairs

let clear_env_keys keys = List.iter (fun k -> Unix.putenv k "") keys

(* fs root for the case (temp FIX dir); paths under it are
   normalized to $FIX in canonical output *)
let fix_root = ref ""

(* http script: (method, url) -> (status, headers, body) queue *)
type http_response = { status : int; headers : (string * string) list; body : string }

let http_queue : ((string * string) * http_response) list ref = ref []
let http_calls : (string * string * string) list ref = ref []

let http_respond ~method_ ~url ~body =
  http_calls := !http_calls @ [ (method_, url, body) ];
  let rec take acc = function
    | [] -> None
    | ((m, u), r) :: rest ->
        if m = method_ && u = url then begin
          http_queue := List.rev acc @ rest;
          Some r
        end
        else take (((m, u), r) :: acc) rest
  in
  take [] !http_queue

(* subprocess script: argv0 -> (exit code, stdout, stderr) *)
let proc_queue : (string * (int * string * string)) list ref = ref []
let proc_calls : string list ref = ref []

let proc_respond argv =
  let key = String.concat " " argv in
  proc_calls := !proc_calls @ [ key ];
  let rec take acc = function
    | [] -> None
    | (k, r) :: rest ->
        if k = key then begin
          proc_queue := List.rev acc @ rest;
          Some r
        end
        else take ((k, r) :: acc) rest
  in
  take [] !proc_queue

(* terminal script *)
let stdin_bytes = ref ""
let stdin_pos = ref 0
let winsize = ref (80, 24)
let is_tty = ref false

let read_stdin_byte () =
  if !stdin_pos >= String.length !stdin_bytes then None
  else begin
    let c = !stdin_bytes.[!stdin_pos] in
    incr stdin_pos;
    Some c
  end

(* pty script: output bytes a spawned pty child emits *)
let pty_output = ref ""
let pty_pid_counter = ref 10000
let pty_inputs : string list ref = ref []

let reset () =
  clock := 1700000000000L;
  rand_counter := 0;
  id_counter := 0;
  log_lines := [];
  http_queue := [];
  http_calls := [];
  proc_queue := [];
  proc_calls := [];
  stdin_bytes := "";
  stdin_pos := 0;
  winsize := (80, 24);
  is_tty := false;
  pty_output := "";
  pty_pid_counter := 10000;
  pty_inputs := []

(* S2: http raw/exit scripting + simulated provider script *)

type http_script = {
  raw : string option;
  status : int;
  headers : (string * string) list;
  body : string;
  exit_code : int;
  stderr : string;
  spawn_error : string option;
}

let http_scripts : ((string * string) * http_script) list ref = ref []

let http_script_of ~method_ ~url =
  let rec go acc = function
    | [] -> None
    | ((m, u), script) :: rest ->
        if m = method_ && u = url then begin
          http_scripts := List.rev acc @ rest;
          Some script
        end
        else go (((m, u), script) :: acc) rest
  in
  go [] !http_scripts

let quote s = Printf.sprintf "%S" s

let http_log_call ~method_ ~url ~body =
  log
    (Printf.sprintf "http %s %s %s" method_ url
       (quote (Option.value body ~default:"")))

(* simulated provider script *)
let sim_started = ref false
let sim_generation = ref 0
let sim_registrations : Json.t list ref = ref []
let sim_ensure_error : string option ref = ref None
let sim_url = ref "ws://127.0.0.1:4096"

type sim_invoke = {
  updates : Json.t list;
  completion : Json.t;
}

let sim_invokes : sim_invoke list ref = ref []
let sim_stream_chunks : string list ref = ref []
let sim_stream_error : string option ref = ref None

let sim_pop_invoke () =
  match !sim_invokes with
  | [] -> None
  | head :: rest ->
      sim_invokes := rest;
      Some head
