(* Oracle stub for Sqlite_store: scripted tables for the asset
   index, durable events and stats aggregates; the SQL surface
   Session_deep references compiles but is never reached with
   db = None. *)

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

type t = { scripted : unit }

let scripted_db = { scripted = () }

let hex_encode s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c)))
    s;
  Buffer.contents buf

let sql_text s = "CAST(x'" ^ hex_encode s ^ "' AS TEXT)"
let sql_text_opt = function None -> "NULL" | Some s -> sql_text s
let sql_int n = string_of_int n
let sql_int64 n = Int64.to_string n

let exec _store _script = Ok []
let query _store _columns _rest = Ok []
let query_one _store _columns _rest = Ok None

let message_seq _store _session_id _message_id = None

let instruction_fork_seed _store ~parent_id:_ ~child_id:_ ~copied_seq:_ = ()

(* ---------- assets ---------- *)

type asset_row = {
  asset_id : string;
  asset_session_id : string;
  asset_message_id : string;
  asset_seq : int;
  asset_position : int;
  asset_call_id : string option;
  asset_source : string;
  asset_type : string;
  asset_mime : string;
  asset_name : string option;
  asset_key : string;
  asset_blob_id : string option;
  asset_path : string option;
  asset_environment_id : string option;
  asset_bytes : int option;
  asset_width : int option;
  asset_height : int option;
  asset_duration_ms : int option;
  asset_text : string option;
  asset_time_created : int64;
  asset_time_updated : int64;
}

type asset_diff = {
  added : asset_row list;
  updated : asset_row list;
  removed : asset_row list;
}

let script_assets : asset_row list ref = ref []
let script_revert_seq : (string * int) list ref = ref []

let list_session_assets _store session_id =
  let boundary =
    match List.assoc_opt session_id !script_revert_seq with
    | Some seq -> seq
    | None -> max_int
  in
  Ok
    (!script_assets
    |> List.filter (fun row ->
           row.asset_session_id = session_id && row.asset_seq < boundary)
    |> List.sort (fun a b ->
           let by_seq = compare a.asset_seq b.asset_seq in
           if by_seq <> 0 then by_seq
           else compare a.asset_position b.asset_position))

(* ---------- durable events ---------- *)

type durable_event = {
  event_id : string;
  aggregate_id : string;
  seq : int;
  created : int64;
  type_ : string;
  data : Json.t;
}

let script_events : durable_event list ref = ref []

let event_latest_seq _store aggregate_id =
  List.fold_left
    (fun acc event ->
      if event.aggregate_id = aggregate_id then
        match acc with
        | Some seq -> Some (max seq event.seq)
        | None -> Some event.seq
      else acc)
    None !script_events

let event_log_read _store ~aggregate_id ~after ?(limit = 512) () =
  !script_events
  |> List.filter (fun event ->
         event.aggregate_id = aggregate_id && event.seq > after)
  |> List.sort (fun a b -> compare a.seq b.seq)
  |> List.filteri (fun index _ -> index < limit)

let event_scan_type _store ~type_ =
  !script_events
  |> List.filter (fun event -> event.type_ = type_)
  |> List.sort (fun a b ->
         let by_agg = String.compare a.aggregate_id b.aggregate_id in
         if by_agg <> 0 then by_agg else compare a.seq b.seq)

(* ---------- stats ---------- *)

type compaction_usage = {
  usage_input : float;
  usage_output : float;
  usage_reasoning : float;
  usage_cache_read : float;
  usage_cache_write : float;
  usage_cost : float;
}

type stats_main = {
  main_sessions : int;
  main_subagents : int;
  main_prompts : int;
  main_steps : int;
  main_input : float;
  main_output : float;
  main_reasoning : float;
  main_cache_read : float;
  main_cache_write : float;
  main_cost : float;
}

type stats_model = {
  model_provider : string;
  model_id : string;
  model_variant : string option;
  model_steps : int;
  model_input : float;
  model_output : float;
  model_reasoning : float;
  model_cache_read : float;
  model_cache_write : float;
  model_cost : float;
}

type stats_tool = {
  tool_name : string option;
  tool_calls : int;
  tool_succeeded : int;
  tool_failed : int;
  tool_unfinished : int;
  tool_durations : float list;
}

let script_stats_main : stats_main option ref = ref None
let script_stats_models : stats_model list option ref = ref None
let script_stats_tools : stats_tool list option ref = ref None
let script_stats_activity : (string * int) list option ref = ref None
let script_stats_compaction : compaction_usage option ref = ref None

let stats_main_usage _store ~session_ids ~from_ms:_ ~to_ms:_ =
  if session_ids = [] then None else !script_stats_main

let stats_models _store ~session_ids:_ ~from_ms:_ ~to_ms:_ =
  !script_stats_models

let stats_tools _store ~session_ids:_ ~from_ms:_ ~to_ms:_ =
  !script_stats_tools

let stats_activity _store ~session_ids:_ ~from_ms:_ ~to_ms:_ ~day_expr:_ =
  !script_stats_activity

let stats_compaction_usage _store ~session_ids ~from_ms:_ ~to_ms:_ =
  if session_ids = [] then None else !script_stats_compaction
