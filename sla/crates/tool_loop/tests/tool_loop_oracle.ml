(* Oracle for the tool_loop SLA port (batch AF2): runs the
   real lib/tool_loop.ml against mirror stubs with
   scripted host handlers and prints canonical observable
   lines mirrored by tool_loop_harness.sla. *)

let bool_text b = if b then "true" else "false"

let esc s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (fun c ->
      match Char.code c with
      | 34 -> Buffer.add_string b "\\\""
      | 92 -> Buffer.add_string b "\\\\"
      | 10 -> Buffer.add_string b "\\n"
      | 13 -> Buffer.add_string b "\\r"
      | 9 -> Buffer.add_string b "\\t"
      | code when code < 32 || code >= 127 ->
          Buffer.add_string b (Printf.sprintf "\\%03d" code)
      | _ -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

let hex16 f = Printf.sprintf "%016Lx" (Int64.bits_of_float f)

let rec show_json = function
  | Message.Null -> "null"
  | Message.Bool b -> bool_text b
  | Message.Int i -> string_of_int i
  | Message.Float f -> "F" ^ hex16 f
  | Message.String s -> esc s
  | Message.Array items ->
      "[" ^ String.concat "," (List.map show_json items) ^ "]"
  | Message.Object fields ->
      "{"
      ^ String.concat ","
          (List.map (fun (k, v) -> esc k ^ ":" ^ show_json v) fields)
      ^ "}"

let rec show_j = function
  | Json.Null -> "null"
  | Json.Bool b -> bool_text b
  | Json.Number s -> "N" ^ s
  | Json.String s -> esc s
  | Json.Array items -> "[" ^ String.concat "," (List.map show_j items) ^ "]"
  | Json.Object fields ->
      "{"
      ^ String.concat ","
          (List.map (fun (k, v) -> esc k ^ ":" ^ show_j v) fields)
      ^ "}"

let show_meta = function
  | None -> "-"
  | Some fields ->
      "{"
      ^ String.concat ","
          (List.map (fun (k, v) -> k ^ "=" ^ show_json v) fields)
      ^ "}"

let show_pairs pairs =
  "{" ^ String.concat "," (List.map (fun (k, v) -> k ^ "=" ^ v) pairs) ^ "}"

let show_strs items = "[" ^ String.concat "," items ^ "]"

let show_opt_json = function None -> "-" | Some j -> show_json j

let show_parts parts =
  "["
  ^ String.concat ";"
      (List.map
         (function
           | Message.ToolText { text } -> "T" ^ esc text
           | Message.ToolFile { uri; mime; name } ->
               "F" ^ esc uri ^ "," ^ esc mime ^ ","
               ^ (match name with None -> "-" | Some n -> esc n))
         parts)
  ^ "]"

let show_err (e : Message.error) =
  esc e.type_ ^ ":" ^ esc e.message ^ ":"
  ^ (match e.status with None -> "-" | Some n -> string_of_int n)
  ^ ":"
  ^ match e.retryAfterMs with None -> "-" | Some n -> string_of_int n

let show_state = function
  | Message.Tool { state; _ } -> (
      match state with
      | Message.Streaming { input } -> "streaming:" ^ esc input
      | Message.Running { input; metadata; data } ->
          "running:input=" ^ show_json (Message.Object input) ^ ":meta="
          ^ show_json (Message.Object metadata) ^ ":data=" ^ show_opt_json data
      | Message.Completed { input; content; metadata } ->
          "completed:input=" ^ show_json (Message.Object input) ^ ":content="
          ^ show_parts content ^ ":meta=" ^ show_meta metadata
      | Message.Error { input; error; content; metadata } ->
          "error:input=" ^ show_json (Message.Object input) ^ ":error="
          ^ show_err error ^ ":content="
          ^ (match content with None -> "-" | Some parts -> show_parts parts)
          ^ ":meta=" ^ show_meta metadata)
  | _ -> "-"

let opt_time = function None -> "-" | Some t -> Int64.to_string t

let print_settled ?(show_times = true) (s : Tool_loop.settled) =
  let kind, content, meta, output, error =
    match s.outcome with
    | Tool_loop.Completed { content; metadata; output } ->
        ("completed", show_parts content, show_meta metadata, show_opt_json output, "-")
    | Tool_loop.Failed e -> ("failed", "[]", "-", "-", show_err e)
    | Tool_loop.Declined ->
        ("declined", "[]", "-", "-", show_err (Tool_loop.declined_error_for s.call))
  in
  let times =
    if not show_times then "-"
    else
      match s.content with
      | Message.Tool { time_created; time_ran; time_completed; _ } ->
          Int64.to_string time_created ^ "," ^ opt_time time_ran ^ ","
          ^ opt_time time_completed
      | _ -> "-"
  in
  print_endline
    ("settled id=" ^ esc s.call.id ^ " name=" ^ esc s.call.name ^ " pe="
    ^ bool_text s.call.provider_executed ^ " kind=" ^ kind ^ " content=" ^ content
    ^ " meta=" ^ meta ^ " output=" ^ output ^ " error=" ^ error ^ " errmeta="
    ^ show_meta s.error_metadata ^ " state=" ^ show_state s.content ^ " times="
    ^ times ^ " result=" ^ show_json (Tool_loop.tool_result_json s))

(* ---------- logs ---------- *)

let ask_log : string list ref = ref []
let save_log : string list ref = ref []
let progress_log : string list ref = ref []
let discover_log : string list ref = ref []
let form_log : string list ref = ref []
let misc_log : string list ref = ref []

let log_to r line = r := !r @ [ line ]

(* ---------- script queues ---------- *)

type ask_reply = AOnce | AAlways | AReject of string option

let ask_q : ask_reply list ref = ref []

let pop_ask () =
  match !ask_q with
  | r :: rest ->
      ask_q := rest;
      r
  | [] -> AReject (Some Permission.permission_rejected_feedback)

type hosted_res = {
  h_ok : bool;
  h_content : string;
  h_output : Message.json option;
  h_meta : (string * Message.json) list option;
  h_fail_type : string;
  h_fail_msg : string;
  h_fail_meta : (string * Message.json) list option;
  h_progress : (string * Message.json) list option;
}

let hosted_ok content output meta =
  {
    h_ok = true;
    h_content = content;
    h_output = output;
    h_meta = meta;
    h_fail_type = "tool.execution";
    h_fail_msg = "";
    h_fail_meta = None;
    h_progress = None;
  }

let hosted_err type_ message meta =
  {
    h_ok = false;
    h_content = "";
    h_output = None;
    h_meta = None;
    h_fail_type = type_;
    h_fail_msg = message;
    h_fail_meta = meta;
    h_progress = None;
  }

let sub_q : hosted_res list ref = ref []
let web_q : hosted_res list ref = ref []
let cls_q : hosted_res list ref = ref []

let pop_hosted q =
  match !q with
  | r :: rest ->
      q := rest;
      r
  | [] -> hosted_err "tool.execution" "script exhausted" None

let question_q : Tool_task.Question.form_state list ref = ref []

let pop_question () =
  match !question_q with
  | r :: rest ->
      question_q := rest;
      r
  | [] -> Tool_task.Question.Cancelled None

let wait_q : (string, string) result list ref = ref []
let cancel_q : (string, string) result list ref = ref []
let structured_q : (string, string) result list ref = ref []

let pop_str q =
  match !q with
  | r :: rest ->
      q := rest;
      r
  | [] -> Error "script exhausted"

type ns_res = {
  n_ok : bool;
  n_content : string;
  n_output : Message.json option;
  n_meta : (string * Message.json) list option;
  n_err : string;
  n_raise : int;
  n_raise_msg : string;
  n_publish : Permission.publish_target option;
  n_leaf : Permission.leaf_request option;
  n_pending : Message.tool_content list option;
}

let ns_ok content output meta =
  {
    n_ok = true;
    n_content = content;
    n_output = output;
    n_meta = meta;
    n_err = "";
    n_raise = 0;
    n_raise_msg = "";
    n_publish = None;
    n_leaf = None;
    n_pending = None;
  }

let ns_err err = { (ns_ok "" None None) with n_ok = false; n_err = err }

let ns_q : ns_res list ref = ref []

let pop_ns () =
  match !ns_q with
  | r :: rest ->
      ns_q := rest;
      r
  | [] -> ns_err "script exhausted"

type media_res = {
  m_ok : bool;
  m_content : string;
  m_output : Message.json option;
  m_meta : (string * Message.json) list option;
  m_err : string;
  m_leaf : Permission.leaf_request option;
}

let media_ok content output meta =
  {
    m_ok = true;
    m_content = content;
    m_output = output;
    m_meta = meta;
    m_err = "";
    m_leaf = None;
  }

let media_err err = { (media_ok "" None None) with m_ok = false; m_err = err }

let media_q : media_res list ref = ref []

let pop_media () =
  match !media_q with
  | r :: rest ->
      media_q := rest;
      r
  | [] -> media_err "script exhausted"

type cd_res = {
  c_ok : bool;
  c_content : string;
  c_output : Message.json option;
  c_meta : (string * Message.json) list option;
  c_err : string;
  c_auth :
    (string * string list * string list option * (string * Message.json) list)
    option;
}

let cd_ok content output meta =
  {
    c_ok = true;
    c_content = content;
    c_output = output;
    c_meta = meta;
    c_err = "";
    c_auth = None;
  }

let cd_err err = { (cd_ok "" None None) with c_ok = false; c_err = err }

let cd_q : cd_res list ref = ref []

let pop_cd () =
  match !cd_q with
  | r :: rest ->
      cd_q := rest;
      r
  | [] -> cd_err "script exhausted"

type sim_res = {
  s_ok : bool;
  s_parts : Message.tool_content list;
  s_output : Message.json option;
  s_meta : (string * Message.json) list option;
  s_err : string;
}

let sim_ok parts output meta =
  { s_ok = true; s_parts = parts; s_output = output; s_meta = meta; s_err = "" }

let sim_err err = { (sim_ok [] None None) with s_ok = false; s_err = err }

let sim_q : sim_res list ref = ref []

let pop_sim () =
  match !sim_q with
  | r :: rest ->
      sim_q := rest;
      r
  | [] -> sim_err "script exhausted"

type hook_res = {
  k_kind : int;
  k_parts : Message.tool_content list;
  k_meta : (string * Message.json) list option;
  k_output : Message.json option;
  k_fail_type : string;
  k_fail_msg : string;
}

let hook_q : hook_res list ref = ref []

let pop_hook () =
  match !hook_q with
  | r :: rest ->
      hook_q := rest;
      r
  | [] ->
      {
        k_kind = 1;
        k_parts = [];
        k_meta = None;
        k_output = None;
        k_fail_type = "tool.execution";
        k_fail_msg = "script exhausted";
      }

type env_res = {
  e_ok : bool;
  e_content : string;
  e_meta_j : Json.t;
  e_out_name : string;
  e_out_status : string;
  e_out_scope : Tool_hooks.Env_secret.scope;
  e_err : string;
  e_err_meta : Json.t option;
  e_observe : bool;
}

let env_q : env_res list ref = ref []

let pop_env () =
  match !env_q with
  | r :: rest ->
      env_q := rest;
      r
  | [] ->
      {
        e_ok = false;
        e_content = "";
        e_meta_j = Json.Object [];
        e_out_name = "";
        e_out_status = "";
        e_out_scope = Tool_hooks.Env_secret.Project;
        e_err = "script exhausted";
        e_err_meta = None;
        e_observe = false;
      }

type skill_entry = SFound of Instructions.skill | SNone | SErr of string

let skill_table : (string * skill_entry) list ref = ref []

let next_q : (Turn.result, string) result list ref = ref []

let pop_next () =
  match !next_q with
  | r :: rest ->
      next_q := rest;
      r
  | [] -> Error "script exhausted"

(* ---------- case config ---------- *)

let cfg_cwd = ref "/work"
let cfg_location : string option ref = ref None
let cfg_session = ref "ses_1"
let cfg_message_id : string option ref = ref None
let cfg_policy : Permission.rule list ref = ref []
let cfg_saved : (string * string) list ref = ref []
let cfg_unattended : Permission.rule list option ref = ref None
let cfg_managed : Permission.managed_statement list ref = ref []
let cfg_scope : string option ref = ref None
let cfg_last_step = ref false
let cfg_ends_turn : string option ref = ref None
let cfg_formatter : string list option ref = ref None
let cfg_codemode = ref false
let cfg_parent : string option ref = ref None
let cfg_todo_enabled : bool option ref = ref None
let cfg_full_codemode = ref false
let cfg_structured = ref false
let cfg_question = ref false
let cfg_subagent = ref false
let cfg_websearch = ref false
let cfg_namespace = ref false
let cfg_skill_resolve = ref false
let cfg_discover = ref false
let cfg_wait = ref false
let cfg_cancel = ref false
let cfg_env_secret = ref false
let cfg_shell_env : (string * string) list option ref = ref None
let cfg_redactor : (string * string) list option ref = ref None
let cfg_media = ref false
let cfg_cd = ref false
let cfg_automation = ref false
let cfg_subagent_join = ref false
let cfg_codemode_shell_timeout = ref false
let cfg_wait_offered = ref false
let cfg_classify = ref false
let cfg_tool_output : (int * int) option ref = ref None
let cfg_shell_select : string option ref = ref None
let cfg_progress = ref false
let cfg_agent : string option ref = ref None
let cfg_home : string option ref = ref None
let cfg_simulated_tools : (string * string) list ref = ref []
let cfg_simulated = ref false
let cfg_hook = ref false
let cfg_transport_interrupted = ref false
let cfg_session_interrupted : string list ref = ref []

let todo_state = ref (Tool_task.Todo.create_state ())
let saved_ref : (string * string) list ref = ref []
let current_ctx : Tool_loop.context option ref = ref None

let reset_case () =
  Message.reset_clock ();
  Permission.reset_counter ();
  Tool_loop.execute_hook := None;
  Permission.leaf_authorizer := None;
  Permission.publish_authorizer := None;
  Permission.pending_tool_content := None;
  Tool_hooks.Env_secret.form_tool := None;
  Tool_hooks.Env_secret.last_error_metadata := None;
  ask_log := [];
  save_log := [];
  progress_log := [];
  discover_log := [];
  form_log := [];
  misc_log := [];
  ask_q := [];
  sub_q := [];
  web_q := [];
  cls_q := [];
  question_q := [];
  wait_q := [];
  cancel_q := [];
  structured_q := [];
  ns_q := [];
  media_q := [];
  cd_q := [];
  sim_q := [];
  hook_q := [];
  env_q := [];
  skill_table := [];
  next_q := [];
  cfg_cwd := "/work";
  cfg_location := None;
  cfg_session := "ses_1";
  cfg_message_id := None;
  cfg_policy := [];
  cfg_saved := [];
  cfg_unattended := None;
  cfg_managed := [];
  cfg_scope := None;
  cfg_last_step := false;
  cfg_ends_turn := None;
  cfg_formatter := None;
  cfg_codemode := false;
  cfg_parent := None;
  cfg_todo_enabled := None;
  cfg_full_codemode := false;
  cfg_structured := false;
  cfg_question := false;
  cfg_subagent := false;
  cfg_websearch := false;
  cfg_namespace := false;
  cfg_skill_resolve := false;
  cfg_discover := false;
  cfg_wait := false;
  cfg_cancel := false;
  cfg_env_secret := false;
  cfg_shell_env := None;
  cfg_redactor := None;
  cfg_media := false;
  cfg_cd := false;
  cfg_automation := false;
  cfg_subagent_join := false;
  cfg_codemode_shell_timeout := false;
  cfg_wait_offered := false;
  cfg_classify := false;
  cfg_tool_output := None;
  cfg_shell_select := None;
  cfg_progress := false;
  cfg_agent := None;
  cfg_home := None;
  cfg_simulated_tools := [];
  cfg_simulated := false;
  cfg_hook := false;
  cfg_transport_interrupted := false;
  cfg_session_interrupted := [];
  Provider_transport.interrupted_flag := false;
  Session_execution.interrupted_sessions := [];
  todo_state := Tool_task.Todo.create_state ();
  saved_ref := [];
  current_ctx := None

let case_tail () =
  List.iter print_endline !ask_log;
  List.iter print_endline !save_log;
  List.iter print_endline !progress_log;
  List.iter print_endline !discover_log;
  List.iter print_endline !form_log;
  List.iter print_endline !misc_log;
  let declined =
    match !current_ctx with Some ctx -> !(ctx.Tool_loop.declined) | None -> false
  in
  let saved = !saved_ref in
  let todos = (!todo_state).Tool_task.Todo.current in
  print_endline
    ("declined=" ^ bool_text declined ^ " saved=["
    ^ String.concat "," (List.map (fun (a, r) -> a ^ "=" ^ r) saved)
    ^ "] todos=["
    ^ String.concat ","
        (List.map
           (fun (t : Tool_task.Todo.info) ->
             esc t.content ^ ":" ^ Tool_task.Todo.status_to_string t.status)
           todos)
    ^ "] clock=" ^ Int64.to_string !Message.clock)

let begin_case name =
  reset_case ();
  print_endline ("CASE " ^ name)

(* ---------- handlers ---------- *)

let ask_line (r : Permission.request) =
  "ask id=" ^ r.id ^ " sess=" ^ r.session_id ^ " action=" ^ r.action ^ " res="
  ^ show_strs r.resources ^ " save="
  ^ (match r.save with None -> "-" | Some items -> show_strs items)
  ^ " src="
  ^ (match r.source with
     | None -> "-"
     | Some s -> s.message_id ^ "/" ^ s.id)
  ^ " req=" ^ bool_text r.required ^ " meta=" ^ show_pairs r.metadata ^ " metaj="
  ^ show_meta r.metadata_json ^ " scope="
  ^ (match r.scope with None -> "-" | Some s -> s)
  ^ " tool="
  ^ (match r.tool_name with None -> "-" | Some s -> s)
  ^ " input=" ^ show_opt_json r.tool_input ^ " files=" ^ show_opt_json r.files

let ask_handler (request : Permission.request) =
  log_to ask_log (ask_line request);
  match pop_ask () with
  | AOnce -> (Permission.Once, None)
  | AAlways -> (Permission.Always, None)
  | AReject feedback -> (Permission.Reject, feedback)

let on_save_handler action resource =
  log_to save_log ("save " ^ action ^ " " ^ resource)

let progress_handler ~id meta =
  log_to progress_log ("progress id=" ^ id ^ " meta=" ^ show_meta (Some meta))

let discover_handler (info : Tool_read.discover_info) =
  log_to discover_log
    ("discover abs=" ^ info.absolute ^ " dir=" ^ bool_text info.is_directory
   ^ " ext=" ^ bool_text info.external_)

let form_line (req : Tool_task.Question.form_request) =
  let field_line (f : Tool_task.Question.field) =
    f.key ^ ":" ^ f.title ^ ":" ^ f.description ^ ":" ^ f.type_
    ^ ":custom=" ^ bool_text f.custom ^ ":opts=["
    ^ String.concat ","
        (List.map (fun (a, b, c) -> a ^ "=" ^ b ^ "=" ^ c) f.options)
    ^ "]"
  in
  "form sess=" ^ req.session_id ^ " title=" ^ req.title ^ " meta="
  ^ show_j req.metadata ^ " fields=["
  ^ String.concat "," (List.map field_line req.fields)
  ^ "]"

let question_handler (req : Tool_task.Question.form_request) =
  log_to form_log (form_line req);
  pop_question ()

let hosted_handler q ((_input, sink) :
    Message.json * ((string * Message.json) list -> unit)) =
  let r = pop_hosted q in
  (match r.h_progress with Some meta -> sink meta | None -> ());
  if r.h_ok then Ok (r.h_content, r.h_output, r.h_meta)
  else
    Error
      (Tool_loop.host_failure ~type_:r.h_fail_type ?metadata:r.h_fail_meta
         r.h_fail_msg)

let classify_handler _input =
  let r = pop_hosted cls_q in
  if r.h_ok then Ok (r.h_content, r.h_output, r.h_meta) else Error r.h_fail_msg

let namespace_handler _qualified _input =
  let r = pop_ns () in
  (match r.n_publish with
   | Some target -> (
       match !Permission.publish_authorizer with
       | Some authorize -> ignore (authorize target)
       | None -> ())
   | None -> ());
  (match r.n_leaf with
   | Some request -> ignore (Permission.assert_leaf request)
   | None -> ());
  (match r.n_pending with
   | Some parts -> Permission.pending_tool_content := Some parts
   | None -> ());
  match r.n_raise with
  | 1 ->
      let code =
        match r.n_raise_msg with
        | "EACCES" -> Unix.EACCES
        | "EISDIR" -> Unix.EISDIR
        | "ENOTDIR" -> Unix.ENOTDIR
        | "EPIPE" -> Unix.EPIPE
        | _ -> Unix.ENOENT
      in
      raise (Unix.Unix_error (code, "ns", ""))
  | 2 -> raise (Sys_error r.n_raise_msg)
  | 3 -> raise (Failure r.n_raise_msg)
  | 4 -> raise (Invalid_argument r.n_raise_msg)
  | 5 -> raise Tool_loop.Declined_call
  | 6 -> raise Tool_loop.Interrupted_call
  | _ -> if r.n_ok then Ok (r.n_content, r.n_output, r.n_meta) else Error r.n_err

let media_handler _name _input =
  let r = pop_media () in
  (match r.m_leaf with
   | Some request -> ignore (Permission.assert_leaf request)
   | None -> ());
  if r.m_ok then Ok (r.m_content, r.m_output, r.m_meta) else Error r.m_err

let cd_handler authorize _path =
  let r = pop_cd () in
  match r.c_auth with
  | Some (action, resources, save, metadata) -> (
      match authorize ~action ~resources ~save ~metadata with
      | Error message -> Error message
      | Ok () ->
          if r.c_ok then Ok (r.c_content, r.c_output, r.c_meta) else Error r.c_err)
  | None -> if r.c_ok then Ok (r.c_content, r.c_output, r.c_meta) else Error r.c_err

let env_handler (_input : Tool_hooks.Env_secret.input) =
  let r = pop_env () in
  if r.e_observe then
    log_to misc_log
      ("form_tool="
      ^
      match !Tool_hooks.Env_secret.form_tool with
      | None -> "-"
      | Some (msg, id) -> msg ^ "/" ^ id);
  (match r.e_err_meta with
   | Some meta -> Tool_hooks.Env_secret.last_error_metadata := Some meta
   | None -> ());
  if r.e_ok then
    Ok
      {
        Tool_hooks.Env_secret.output =
          {
            Tool_hooks.Env_secret.name = r.e_out_name;
            status = r.e_out_status;
            scope = r.e_out_scope;
          };
        content = r.e_content;
        metadata = r.e_meta_j;
      }
  else Error r.e_err

let skill_resolve_handler id =
  match List.assoc_opt id !skill_table with
  | Some (SFound skill) -> Ok (Some skill)
  | Some SNone -> Ok None
  | Some (SErr err) -> Error err
  | None -> Ok None

let simulated_handler _name _input =
  let r = pop_sim () in
  if r.s_ok then Ok (r.s_parts, r.s_output, r.s_meta) else Error r.s_err

let hook_handler _ctx call =
  let r = pop_hook () in
  match r.k_kind with
  | 0 ->
      Tool_loop.settle call
        (Tool_loop.Completed
           { content = r.k_parts; metadata = r.k_meta; output = r.k_output })
  | 2 -> Tool_loop.settle call Tool_loop.Declined
  | _ -> Tool_loop.failed call r.k_fail_type r.k_fail_msg

let make_ctx () =
  Provider_transport.interrupted_flag := !cfg_transport_interrupted;
  Session_execution.interrupted_sessions := !cfg_session_interrupted;
  saved_ref := !cfg_saved;
  let ctx =
    Tool_loop.make_context ~cwd:!cfg_cwd ?location:!cfg_location
      ~session_id:!cfg_session ?message_id:!cfg_message_id
      ~policy:(Permission.Rules !cfg_policy) ~saved:saved_ref
      ?unattended:!cfg_unattended ~managed:!cfg_managed ~ask:ask_handler
      ~last_step:!cfg_last_step ?ends_turn_tool:!cfg_ends_turn
      ?formatter:
        (match !cfg_formatter with
         | None -> None
         | Some paths -> Some { Formatter.formatted = paths })
      ~codemode:!cfg_codemode ?todo_enabled:!cfg_todo_enabled
      ~full_codemode:!cfg_full_codemode
      ?structured_output:
        (if !cfg_structured then Some (fun _ -> pop_str structured_q) else None)
      ~todo_state:!todo_state
      ?question_ask:(if !cfg_question then Some question_handler else None)
      ?subagent_handler:
        (if !cfg_subagent then Some (hosted_handler sub_q) else None)
      ?websearch_handler:
        (if !cfg_websearch then Some (hosted_handler web_q) else None)
      ?namespace_handler:(if !cfg_namespace then Some namespace_handler else None)
      ?skill_resolve:
        (if !cfg_skill_resolve then Some skill_resolve_handler else None)
      ?instruction_discover:
        (if !cfg_discover then Some discover_handler else None)
      ?wait_handler:(if !cfg_wait then Some (fun () -> pop_str wait_q) else None)
      ?cancel_handler:
        (if !cfg_cancel then Some (fun _ -> pop_str cancel_q) else None)
      ?env_secret_handler:(if !cfg_env_secret then Some env_handler else None)
      ?shell_env:
        (match !cfg_shell_env with None -> None | Some env -> Some (fun () -> env))
      ?redactor:
        (match !cfg_redactor with
         | None -> None
         | Some needles -> Some (fun () -> Tool_hooks.Env_secret.make_redactor needles))
      ?media_handler:(if !cfg_media then Some media_handler else None)
      ?cd_handler:(if !cfg_cd then Some cd_handler else None)
      ?classify_handler:(if !cfg_classify then Some classify_handler else None)
      ?tool_output:
        (match !cfg_tool_output with
         | None -> None
         | Some (max_lines, max_bytes) ->
             Some (Tool_output.create ~data:"/data" ~max_lines ~max_bytes ()))
      ?shell_select:
        (match !cfg_shell_select with
         | None -> None
         | Some resolved -> Some { Shell_select.resolved })
      ?progress:(if !cfg_progress then Some progress_handler else None)
      ~automation:!cfg_automation ~subagent_join:!cfg_subagent_join
      ~codemode_shell_timeout:!cfg_codemode_shell_timeout
      ~wait_offered:!cfg_wait_offered ?agent_id:!cfg_agent ?home:!cfg_home
      ~simulated_tools:!cfg_simulated_tools
      ?simulated_handler:(if !cfg_simulated then Some simulated_handler else None)
      ?permission_scope:!cfg_scope ~on_save:on_save_handler ()
  in
  ctx.Tool_loop.parent_call_id := !cfg_parent;
  if !cfg_hook then Tool_loop.execute_hook := Some hook_handler;
  current_ctx := Some ctx;
  ctx

(* ---------- json builders ---------- *)

let js s = Message.String s
let ji i = Message.Int i
let jb b = Message.Bool b
let jf f = Message.Float f
let ja items = Message.Array items
let jo fields = Message.Object fields
let jnull = Message.Null

let call id name input = Tool_loop.call ~id ~name input
let call_pe id name input = Tool_loop.call ~provider_executed:true ~id ~name input

let run_call ctx c = print_settled (Tool_loop.execute_call ctx c)

let run_calls ctx calls =
  let settled = Tool_loop.execute_calls ctx calls in
  List.iter (print_settled ~show_times:(List.length calls <= 1)) settled

let finish_name = function
  | Turn.Stop -> "stop"
  | Turn.Length -> "length"
  | Turn.Tool_calls -> "tool_calls"
  | Turn.Content_filter -> "content_filter"
  | Turn.Error -> "error"
  | Turn.Unknown -> "unknown"

let print_step (step : Tool_loop.step_result) =
  print_endline
    ("step settled=" ^ string_of_int (List.length step.settled) ^ " needs="
    ^ bool_text step.needs_continuation ^ " declined=" ^ bool_text step.declined
    ^ " ends=" ^ bool_text step.ends_turn ^ " finish="
    ^ finish_name step.turn.finish.reason);
  List.iter (print_settled ~show_times:false) step.settled

let ac_text text = Message.Text { text; native = None }

let ac_reasoning text =
  Message.Reasoning
    { text; native = None; time_created = None; time_completed = None }

let ac_compaction =
  Message.Compaction_part
    { provider = "p"; id = Some "c1"; encrypted = None; text = Some "sum" }

let ac_tool_running id name input executed =
  Message.Tool
    {
      id;
      name;
      executed;
      native = None;
      state = Message.Running { input; metadata = []; data = None };
      time_created = 0L;
      time_ran = None;
      time_completed = None;
    }

let ac_tool_streaming id name raw executed =
  Message.Tool
    {
      id;
      name;
      executed;
      native = None;
      state = Message.Streaming { input = raw };
      time_created = 0L;
      time_ran = None;
      time_completed = None;
    }

let turn_result content reason invalid : Turn.result =
  {
    Turn.content;
    finish = { Turn.reason; detail = None; raw = None };
    invalid;
  }

let next_handler ~step ~last_step history =
  let settled_total =
    List.fold_left
      (fun acc (entry : Tool_loop.history_entry) ->
        acc + List.length entry.result.settled)
      0 history
  in
  log_to misc_log
    ("next step=" ^ string_of_int step ^ " last=" ^ bool_text last_step ^ " hist="
    ^ string_of_int (List.length history) ^ " settled="
    ^ string_of_int settled_total);
  pop_next ()

let run_loop_case ?max_steps ctx =
  let result = Tool_loop.run_loop ctx ?max_steps ~next:next_handler () in
  let outcome =
    match result.loop_outcome with
    | Tool_loop.Done -> "done"
    | Tool_loop.Declined_stop -> "declined"
    | Tool_loop.Errored message -> "errored:" ^ esc message
  in
  print_endline
    ("loop outcome=" ^ outcome ^ " steps="
    ^ string_of_int (List.length result.steps));
  List.iteri
    (fun i step ->
      print_endline ("hist step=" ^ string_of_int (i + 1));
      print_step step)
    result.steps

(* ---------- cases ---------- *)

let allow_all = [ { Permission.action = "*"; resource = "*"; effect = Permission.Allow } ]

let rule action resource effect = { Permission.action; resource; effect }

let case_registry () =
  begin_case "registry";
  print_endline ("names=" ^ show_strs Tool_loop.names);
  List.iter
    (fun (d : Tool_loop.definition) ->
      let codemode =
        match d.codemode with
        | Tool_loop.Direct -> "direct"
        | Tool_loop.Codemode -> "codemode"
        | Tool_loop.Full_codemode -> "full"
      in
      let freeform =
        match d.freeform with
        | None -> "-"
        | Some (Ai_freeform.Text field) ->
            "text:" ^ (match field with None -> "-" | Some f -> f)
        | Some (Ai_freeform.Lark { grammar; field }) ->
            "lark:" ^ grammar ^ ":" ^ (match field with None -> "-" | Some f -> f)
        | Some (Ai_freeform.Regex { pattern; field }) ->
            "regex:" ^ pattern ^ ":" ^ (match field with None -> "-" | Some f -> f)
      in
      print_endline
        ("def name=" ^ esc d.name ^ " id=" ^ esc d.id ^ " desc=" ^ esc d.description
        ^ " cmdesc="
        ^ (match d.codemode_description with None -> "-" | Some s -> esc s)
        ^ " action=" ^ esc d.permission_action ^ " codemode=" ^ codemode
        ^ " ns="
        ^ (match d.namespace with None -> "-" | Some s -> esc s)
        ^ " leaf=" ^ esc d.leaf_name ^ " idem=" ^ bool_text d.idempotent
        ^ " pinned=" ^ bool_text d.pinned ^ " async="
        ^ (match d.async_ with None -> "-" | Some b -> bool_text b)
        ^ " native=" ^ show_opt_json d.native ^ " freeform=" ^ freeform
        ^ " qualified=" ^ esc (Tool_loop.qualified_path d)))
    Tool_loop.registry;
  print_endline
    ("find_read="
    ^ (match Tool_loop.find "read" with None -> "-" | Some d -> esc d.name)
    ^ " find_missing="
    ^ (match Tool_loop.find "nope" with None -> "-" | Some d -> esc d.name));
  print_endline ("max_steps=" ^ esc Tool_loop.max_steps_prompt);
  case_tail ()

let case_pure () =
  begin_case "pure";
  let j1 =
    jo
      [
        ("s", js "a\"b\\c\nd\re\tf\001g\127h");
        ("i", ji (-42));
        ("f", jf 0.1);
        ("g", jf 2.0);
        ("h", jf 1e21);
        ("b", jb true);
        ("n", jnull);
        ("a", ja [ ji 1; js "x" ]);
        ("o", jo [ ("k", jf (-0.5)) ]);
        ("e", ja []);
        ("eo", jo []);
      ]
  in
  print_endline ("jts=" ^ esc (Tool_loop.json_to_string j1));
  print_endline ("jtsp=" ^ esc (Tool_loop.json_to_string ~indent:(Some 2) j1));
  print_endline
    ("jts2="
    ^ esc
        (Tool_loop.json_to_string
           (jo [ ("a", jf 1e15); ("b", jf 999999999999999.0); ("c", jf 1e-5); ("d", jf 123456789.25) ])));
  let issues5 =
    List.init 5 (fun i -> ("p" ^ string_of_int i, "m" ^ string_of_int i))
  in
  let issues6 = issues5 @ [ ("p5", "m5") ] in
  let issues8 = issues6 @ [ ("p6", "m6"); ("p7", "m7") ] in
  print_endline ("inv0=" ^ esc (Tool_loop.invalid_arguments "tool" [] (jo []) ));
  print_endline ("inv5=" ^ esc (Tool_loop.invalid_arguments "tool" issues5 (jo [ ("x", ji 1) ])));
  print_endline
    ("inv6="
    ^ esc
        (Tool_loop.invalid_arguments ~signature:"{ x: string }" "tool" issues6
           (ja [ js "y" ])));
  print_endline ("inv8=" ^ esc (Tool_loop.invalid_arguments "tool" issues8 jnull));
  print_endline ("b64=" ^ esc (Tool_loop.base64_encode "hello?"));
  print_endline ("b64e=" ^ esc (Tool_loop.base64_encode ""));
  print_endline ("b64p=" ^ esc (Tool_loop.base64_encode "\255\254\253"));
  let diff : Tool_edit.file_diff =
    { file = "f.txt"; patch = "@@ x"; additions = 3; deletions = 1; status = Tool_edit.Modified }
  in
  print_endline ("diff=" ^ show_json (Tool_loop.diff_json diff));
  (* decoder surface *)
  let dec_case name input build =
    match Tool_loop.decoder_of name input with
    | Error message -> print_endline ("dec " ^ name ^ " err=" ^ esc message)
    | Ok decoder ->
        let built = build decoder in
        (match Tool_loop.finish_decode name input decoder (fun () -> built) with
         | Ok value -> print_endline ("dec " ^ name ^ " ok=" ^ value)
         | Error message -> print_endline ("dec " ^ name ^ " err=" ^ esc message))
  in
  dec_case "t" (jo [ ("a", js "v"); ("b", jb true); ("c", ji 7) ]) (fun d ->
      let a = Tool_loop.req_string d "a" in
      let b = Tool_loop.opt_bool d "b" in
      let c = Tool_loop.opt_int d "c" in
      let e = Tool_loop.opt_string d "e" in
      esc a ^ "," ^ (match b with None -> "-" | Some x -> bool_text x) ^ ","
      ^ (match c with None -> "-" | Some x -> string_of_int x) ^ ","
      ^ (match e with None -> "-" | Some x -> esc x));
  dec_case "t" (jo [ ("b", js "x"); ("c", jf 3.0); ("d", jf 3.5) ]) (fun d ->
      let _a = Tool_loop.req_string d "a" in
      let _b = Tool_loop.opt_bool d "b" in
      let c = Tool_loop.opt_int d "c" in
      let _d = Tool_loop.opt_int d "d" in
      "c=" ^ (match c with None -> "-" | Some x -> string_of_int x));
  dec_case "t" (jo [ ("c", ji (-2)) ]) (fun d ->
      let _c = Tool_loop.opt_int ~min:0 d "c" in
      "done");
  dec_case "t" (ja []) (fun _ -> "done");
  case_tail ()

let case_settle () =
  begin_case "settle";
  let c1 = call "c1" "read" (jo [ ("path", js "a.txt") ]) in
  print_settled
    (Tool_loop.settle c1
       (Tool_loop.Completed
          {
            content = [ Message.ToolText { text = "hi" } ];
            metadata = Some [ ("k", js "v") ];
            output = Some (ji 3);
          }));
  print_settled (Tool_loop.failed c1 "tool.execution" "boom");
  print_settled
    (Tool_loop.failed_with_metadata c1 "unknown" "bad"
       (Some [ ("m", jb true) ]));
  print_settled (Tool_loop.settle c1 Tool_loop.Declined);
  let c2 = call "c2" "question" (jo []) in
  print_settled (Tool_loop.settle c2 Tool_loop.Declined);
  let c3 = call_pe "c3" "read" (jo []) in
  print_settled
    (Tool_loop.settle c3
       (Tool_loop.Completed
          {
            content =
              [
                Message.ToolText { text = "a" };
                Message.ToolFile { uri = "file:///x"; mime = "image/png"; name = Some "x.png" };
              ];
            metadata = None;
            output = None;
          }));
  let failed_meta =
    Tool_loop.failed_with_metadata c1 "tool.execution" "first" (Some [ ("a", ji 1) ])
  in
  print_settled (Tool_loop.with_error_metadata failed_meta (Some [ ("b", ji 2) ]));
  print_settled (Tool_loop.with_error_metadata failed_meta None);
  print_endline
    ("tcj="
    ^ show_json
        (Tool_loop.tool_content_json
           (Message.ToolFile { uri = "u"; mime = "m"; name = None })));
  print_endline
    ("tcj2="
    ^ show_json (Tool_loop.tool_content_json (Message.ToolText { text = "t" })));
  case_tail ()

let case_auth () =
  begin_case "auth";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_call ctx (call "a1" "read" (jo [ ("path", js "a.txt") ]));
  case_tail ();
  begin_case "auth_deny";
  cfg_policy := [ rule "read" "*" Permission.Deny ];
  let ctx = make_ctx () in
  run_call ctx (call "a2" "read" (jo [ ("path", js "a.txt") ]));
  case_tail ();
  begin_case "auth_ask_once";
  cfg_message_id := Some "msg1";
  cfg_scope := Some "scope1";
  ask_q := [ AOnce ];
  let ctx = make_ctx () in
  run_call ctx (call "a3" "read" (jo [ ("path", js "a.txt") ]));
  case_tail ();
  begin_case "auth_ask_always";
  ask_q := [ AAlways; AAlways ];
  let ctx = make_ctx () in
  run_call ctx (call "a4" "read" (jo [ ("path", js "a.txt") ]));
  run_call ctx (call "a5" "read" (jo [ ("path", js "a.txt") ]));
  case_tail ();
  begin_case "auth_reject_feedback";
  ask_q := [ AReject (Some "try another way") ];
  let ctx = make_ctx () in
  run_call ctx (call "a6" "read" (jo [ ("path", js "a.txt") ]));
  case_tail ();
  begin_case "auth_reject_declined";
  ask_q := [ AReject None; AOnce ];
  let ctx = make_ctx () in
  run_call ctx (call "a7" "read" (jo [ ("path", js "a.txt") ]));
  run_call ctx (call "a8" "read" (jo [ ("path", js "b.txt") ]));
  case_tail ();
  begin_case "auth_default_reject";
  let ctx = make_ctx () in
  run_call ctx (call "a9" "read" (jo [ ("path", js "a.txt") ]));
  case_tail ();
  begin_case "auth_saved";
  cfg_saved := [ ("read", "a.txt") ];
  let ctx = make_ctx () in
  run_call ctx (call "a10" "read" (jo [ ("path", js "a.txt") ]));
  run_call ctx (call "a11" "read" (jo [ ("path", js "b.txt") ]));
  case_tail ();
  begin_case "auth_managed_deny";
  cfg_managed :=
    [
      {
        Permission.m_action = "read";
        m_resource = "*";
        m_effect = "deny";
        m_message = "Acme";
      };
    ];
  let ctx = make_ctx () in
  run_call ctx (call "a12" "read" (jo [ ("path", js "a.txt") ]));
  case_tail ();
  begin_case "auth_managed_deny_empty";
  cfg_managed :=
    [
      {
        Permission.m_action = "read";
        m_resource = "a.txt";
        m_effect = "deny";
        m_message = "";
      };
    ];
  let ctx = make_ctx () in
  run_call ctx (call "a13" "read" (jo [ ("path", js "a.txt") ]));
  case_tail ();
  begin_case "auth_managed_ask";
  cfg_managed :=
    [
      {
        Permission.m_action = "read";
        m_resource = "*";
        m_effect = "ask";
        m_message = "";
      };
    ];
  ask_q := [ AOnce ];
  let ctx = make_ctx () in
  run_call ctx (call "a14" "read" (jo [ ("path", js "a.txt") ]));
  case_tail ();
  begin_case "auth_unattended_allow";
  cfg_unattended := Some [ rule "read" "*" Permission.Allow ];
  let ctx = make_ctx () in
  run_call ctx (call "a15" "read" (jo [ ("path", js "a.txt") ]));
  case_tail ();
  begin_case "auth_unattended_deny";
  cfg_unattended := Some [];
  let ctx = make_ctx () in
  run_call ctx (call "a16" "read" (jo [ ("path", js "a.txt") ]));
  case_tail ();
  begin_case "auth_plan_rewrite";
  cfg_agent := Some "plan";
  cfg_home := Some "/home/u";
  cfg_policy := [ rule "edit" "*" Permission.Deny ];
  let ctx = make_ctx () in
  run_call ctx
    (call "a17" "edit"
       (jo [ ("path", js "x.txt"); ("oldString", js "a"); ("newString", js "b") ]));
  case_tail ()

let case_read () =
  begin_case "read";
  cfg_policy := allow_all;
  cfg_discover := true;
  let ctx = make_ctx () in
  run_call ctx (call "r1" "read" (jo [ ("path", js "a.txt") ]));
  run_call ctx (call "r2" "read" (jo [ ("path", js "a.txt"); ("offset", ji 3); ("limit", ji 2) ]));
  run_call ctx (call "r3" "read" (jo [ ("path", js "ERR:gone") ]));
  run_call ctx (call "r4" "read" (jo [ ("path", js "DIR:x") ]));
  run_call ctx (call "r5" "read" (jo [ ("path", js "DIRN:x"); ("offset", ji 2) ]));
  run_call ctx (call "r6" "read" (jo [ ("path", js "DIREMPTY") ]));
  run_call ctx (call "r7" "read" (jo [ ("path", js "MEDIAIMG") ]));
  run_call ctx (call "r8" "read" (jo [ ("path", js "MEDIAIMGERR") ]));
  run_call ctx (call "r9" "read" (jo [ ("path", js "MEDIAIMGBIG") ]));
  run_call ctx (call "r10" "read" (jo [ ("path", js "MEDIAIMGUNAVAIL") ]));
  run_call ctx (call "r11" "read" (jo [ ("path", js "MEDIAPDF") ]));
  run_call ctx (call "r12" "read" (jo [ ("path", js "B64:xyz") ]));
  run_call ctx (call "r13" "read" (jo [ ("path", js "OVERSIZED"); ("offset", ji 9) ]));
  run_call ctx (call "r14" "read" (jo [ ("path", js "EMPTYFILE") ]));
  run_call ctx (call "r15" "read" (jo [ ("path", js "a.txt"); ("limit", ji 0) ]));
  run_call ctx (call "r16" "read" (jo [ ("path", js "TRUNCfile") ]));
  case_tail ();
  begin_case "read_decode";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_call ctx (call "rd1" "read" (jo []));
  run_call ctx (call "rd2" "read" (jo [ ("path", ji 3) ]));
  run_call ctx (call "rd3" "read" (jo [ ("path", js "a"); ("offset", jf 1.5) ]));
  run_call ctx (call "rd4" "read" (jo [ ("path", js "a"); ("offset", jf 2.0) ]));
  run_call ctx (call "rd5" "read" (ja []));
  case_tail ();
  begin_case "read_skill_virtual";
  cfg_policy := allow_all;
  cfg_skill_resolve := true;
  skill_table :=
    [
      ( "sk1",
        SFound
          {
            Instructions.id = "sk1";
            name = "Skill One";
            description = None;
            autoinvoke = None;
            path = "skill://sk1/SKILL.md";
            content = "manifest body";
            files = [ ("SKILL.md", "manifest body"); ("guide.md", "guide body") ];
            origin_server = None;
          } );
    ];
  let ctx = make_ctx () in
  run_call ctx (call "rs1" "read" (jo [ ("path", js "skill://sk1") ]));
  run_call ctx (call "rs2" "read" (jo [ ("path", js "skill://sk1/guide.md") ]));
  run_call ctx (call "rs3" "read" (jo [ ("path", js "skill://sk1/missing.md") ]));
  run_call ctx (call "rs4" "read" (jo [ ("path", js "skill://unknown") ]));
  case_tail ()

let case_files () =
  begin_case "glob_grep";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_call ctx (call "g1" "glob" (jo [ ("pattern", js "*.ml") ]));
  run_call ctx (call "g2" "glob" (jo [ ("pattern", js "none*") ]));
  run_call ctx (call "g3" "glob" (jo [ ("pattern", js "ERR") ]));
  run_call ctx (call "g4" "glob" (jo [ ("pattern", js "*.ml"); ("limit", ji 1) ]));
  run_call ctx (call "g5" "glob" (jo [ ("pattern", js "*.ml"); ("path", js "src"); ("hidden", jb true) ]));
  run_call ctx (call "g6" "grep" (jo [ ("pattern", js "hit") ]));
  run_call ctx (call "g7" "grep" (jo [ ("pattern", js "many") ]));
  run_call ctx (call "g8" "grep" (jo [ ("pattern", js "ERR") ]));
  run_call ctx
    (call "g9" "grep"
       (jo
          [
            ("pattern", js "hit");
            ("path", js "src");
            ("include", js "*.ml");
            ("literal", jb true);
            ("caseSensitive", jb false);
            ("limit", ji 5);
          ]));
  case_tail ();
  begin_case "glob_grep_decode";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_call ctx (call "gd1" "glob" (jo []));
  run_call ctx (call "gd2" "glob" (jo [ ("pattern", js "x"); ("limit", ji 0) ]));
  run_call ctx (call "gd3" "grep" (jo [ ("pattern", ji 1) ]));
  run_call ctx (call "gd4" "grep" (ja []));
  case_tail ();
  begin_case "edit_write_patch";
  cfg_policy := allow_all;
  cfg_formatter := Some [ "fmt.txt"; "f1" ];
  let ctx = make_ctx () in
  run_call ctx
    (call "e1" "edit"
       (jo [ ("path", js "a.txt"); ("oldString", js "a"); ("newString", js "b") ]));
  run_call ctx
    (call "e2" "edit"
       (jo
          [
            ("path", js "fmt.txt");
            ("oldString", js "a");
            ("newString", js "b");
            ("replaceAll", jb true);
          ]));
  run_call ctx
    (call "e3" "edit"
       (jo [ ("path", js "a.txt"); ("oldString", js "a"); ("newString", js "a") ]));
  run_call ctx
    (call "e4" "edit"
       (jo [ ("path", js "a.txt"); ("oldString", js ""); ("newString", js "b") ]));
  run_call ctx
    (call "e5" "edit"
       (jo [ ("path", js "MISS"); ("oldString", js "a"); ("newString", js "b") ]));
  run_call ctx
    (call "e6" "edit"
       (jo [ ("path", js "ERR"); ("oldString", js "a"); ("newString", js "b") ]));
  run_call ctx (call "w1" "write" (jo [ ("path", js "new.txt"); ("content", js "l1\nl2") ]));
  run_call ctx (call "w2" "write" (jo [ ("path", js "fmt.txt"); ("content", js "") ]));
  run_call ctx (call "w3" "write" (jo [ ("path", js "ERR"); ("content", js "x") ]));
  run_call ctx (call "p1" "patch" (jo [ ("patchText", js "diff...") ]));
  run_call ctx (call "p2" "patch" (jo [ ("patchText", js "EXTMETA diff") ]));
  run_call ctx (call "p3" "patch" (jo [ ("patchText", js "EXTACT diff") ]));
  run_call ctx (call "p4" "patch" (jo [ ("patchText", js "ERR diff") ]));
  case_tail ();
  begin_case "edit_decode";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_call ctx (call "ed1" "edit" (jo [ ("path", js "a") ]));
  run_call ctx (call "ed2" "write" (jo [ ("path", js "a"); ("content", ji 1) ]));
  run_call ctx (call "ed3" "patch" (jo []));
  case_tail ()

let case_shell () =
  begin_case "shell";
  cfg_policy := allow_all;
  cfg_shell_env := Some [ ("K1", "V1"); ("K2", "V2") ];
  cfg_shell_select := Some "/bin/zsh";
  cfg_progress := true;
  let ctx = make_ctx () in
  run_call ctx (call "s1" "shell" (jo [ ("command", js "ls -la") ]));
  run_call ctx
    (call "s2" "shell"
       (jo [ ("command", js "make"); ("workdir", js "/tmp"); ("timeout", ji 5000) ]));
  run_call ctx (call "s3" "shell" (jo [ ("command", js "sleep BG") ]));
  run_call ctx (call "s4" "shell" (jo [ ("command", js "run"); ("background", jb true) ]));
  run_call ctx (call "s5" "shell" (jo [ ("command", js "kill SIGNAL") ]));
  run_call ctx (call "s6" "shell" (jo [ ("command", js "fail EXIT3") ]));
  run_call ctx (call "s7" "shell" (jo [ ("command", js "big TRUNC") ]));
  run_call ctx (call "s8" "shell" (jo [ ("command", js "ps PID WALL") ]));
  run_call ctx (call "s9" "shell" (jo [ ("command", js "quiet EMPTYOUT") ]));
  run_call ctx (call "s10" "shell" (jo [ ("command", js "slow TIMEOUT") ]));
  run_call ctx (call "s11" "shell" (jo [ ("command", js "boom ERR") ]));
  run_call ctx (call "s12" "shell" (jo [ ("command", js "stop INT") ]));
  run_call ctx (call "s13" "shell" (jo [ ("command", js "two DENY2") ]));
  case_tail ();
  begin_case "shell_variants";
  cfg_policy := allow_all;
  cfg_codemode := true;
  cfg_codemode_shell_timeout := true;
  cfg_subagent_join := true;
  cfg_wait_offered := true;
  let ctx = make_ctx () in
  run_call ctx (call "sv1" "shell" (jo [ ("command", js "ls"); ("persistent", jb true) ]));
  run_call ctx (call "sv2" "shell" (jo [ ("command", js "ls"); ("timeout", ji 99999999) ]));
  case_tail ();
  begin_case "shell_interrupted";
  cfg_policy := allow_all;
  cfg_transport_interrupted := true;
  let ctx = make_ctx () in
  run_call ctx (call "si1" "shell" (jo [ ("command", js "ls") ]));
  case_tail ();
  begin_case "shell_session_interrupted";
  cfg_policy := allow_all;
  cfg_session_interrupted := [ "ses_1" ];
  let ctx = make_ctx () in
  run_call ctx (call "si2" "shell" (jo [ ("command", js "ls") ]));
  case_tail ();
  begin_case "shell_decode";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_call ctx (call "sd1" "shell" (jo []));
  run_call ctx (call "sd2" "shell" (jo [ ("command", js "ls"); ("timeout", ji (-1)) ]));
  run_call ctx (call "sd3" "shell" (jo [ ("command", js "ls"); ("background", js "x") ]));
  case_tail ()

let question_input =
  jo
    [
      ( "questions",
        ja
          [
            jo
              [
                ("question", js "Pick one?");
                ("header", js "Choice");
                ( "options",
                  ja
                    [
                      jo [ ("label", js "A"); ("description", js "first") ];
                      jo [ ("label", js "B"); ("description", js "second") ];
                    ] );
              ];
            jo
              [
                ("question", js "Pick many?");
                ("header", js "Multi");
                ("multiple", jb true);
                ( "options",
                  ja [ jo [ ("label", js "X"); ("description", js "ex") ] ] );
              ];
          ] );
    ]

let case_question () =
  begin_case "question";
  cfg_policy := allow_all;
  cfg_question := true;
  cfg_message_id := Some "msg9";
  question_q :=
    [
      Tool_task.Question.Answered
        [
          ("q0", Tool_task.Question.Single "A");
          ("q1", Tool_task.Question.Multiple [ "X"; "Y" ]);
        ];
    ];
  let ctx = make_ctx () in
  run_call ctx (call "q1" "question" question_input);
  case_tail ();
  begin_case "question_partial";
  cfg_policy := allow_all;
  cfg_question := true;
  question_q :=
    [ Tool_task.Question.Answered [ ("q0", Tool_task.Question.Single "B") ] ];
  let ctx = make_ctx () in
  run_call ctx (call "q2" "question" question_input);
  case_tail ();
  begin_case "question_cancel_msg";
  cfg_policy := allow_all;
  cfg_question := true;
  question_q := [ Tool_task.Question.Cancelled (Some "not now") ];
  let ctx = make_ctx () in
  run_call ctx (call "q3" "question" question_input);
  case_tail ();
  begin_case "question_cancel_none";
  cfg_policy := allow_all;
  cfg_question := true;
  question_q := [ Tool_task.Question.Cancelled None ];
  let ctx = make_ctx () in
  run_call ctx (call "q4" "question" question_input);
  case_tail ();
  begin_case "question_no_handler";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_call ctx (call "q5" "question" question_input);
  case_tail ();
  begin_case "question_codemode_parent";
  cfg_policy := allow_all;
  cfg_question := true;
  cfg_codemode := true;
  cfg_parent := Some "parent1";
  question_q := [ Tool_task.Question.Answered [] ];
  let ctx = make_ctx () in
  run_call ctx (call "q6" "question" question_input);
  case_tail ();
  begin_case "question_decode";
  cfg_policy := allow_all;
  cfg_question := true;
  let ctx = make_ctx () in
  run_call ctx (call "qd1" "question" (jo []));
  run_call ctx (call "qd2" "question" (jo [ ("questions", ja []) ]));
  run_call ctx
    (call "qd3" "question"
       (jo
          [
            ( "questions",
              ja
                [
                  jo
                    [
                      ("question", js "Q?");
                      ("header", js "H");
                      ("options", ja [ jo [ ("label", js "A") ] ]);
                      ("multiple", js "yes");
                    ];
                ] );
          ]));
  run_call ctx (call "qd4" "question" (ja []));
  case_tail ()

let todo_input todos =
  jo
    [
      ( "todos",
        ja
          (List.map
             (fun (content, status) ->
               jo [ ("content", js content); ("status", js status) ])
             todos) );
    ]

let case_todo () =
  begin_case "todo";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_call ctx (call "t1" "todowrite" (todo_input []));
  run_call ctx
    (call "t2" "todowrite"
       (todo_input
          [
            ("first task", "completed");
            ("second \"quoted\"", "in_progress");
            ("third", "pending");
            ("fourth", "cancelled");
          ]));
  run_call ctx (call "t3" "todowrite" (todo_input [ ("only", "pending") ]));
  case_tail ();
  begin_case "todo_disabled";
  cfg_policy := allow_all;
  cfg_todo_enabled := Some false;
  let ctx = make_ctx () in
  run_call ctx (call "t4" "todowrite" (todo_input []));
  case_tail ();
  begin_case "todo_decode";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_call ctx (call "td1" "todowrite" (jo []));
  run_call ctx
    (call "td2" "todowrite"
       (jo [ ("todos", ja [ jo [ ("content", js "x"); ("status", js "bogus") ] ]) ]));
  run_call ctx
    (call "td3" "todowrite" (jo [ ("todos", ja [ jo [ ("status", js "pending") ] ]) ]));
  run_call ctx (call "td4" "todowrite" (ja []));
  case_tail ()

let case_subagent_web () =
  begin_case "subagent";
  cfg_policy := allow_all;
  cfg_subagent := true;
  cfg_progress := true;
  sub_q :=
    [
      {
        (hosted_ok "sub done" (Some (jo [ ("id", js "ses_9") ]))
           (Some [ ("agent", js "build") ]))
        with
        h_progress = Some [ ("stage", js "working") ];
      };
      hosted_err "unknown" "sub exploded" (Some [ ("code", ji 7) ]);
    ];
  let ctx = make_ctx () in
  run_call ctx
    (call "sa1" "subagent"
       (jo
          [
            ("agent", js "build");
            ("description", js "do it");
            ("prompt", js "please");
            ("model", js "m1");
            ("sessionID", js "ses_42");
          ]));
  run_call ctx
    (call "sa2" "subagent"
       (jo [ ("agent", js "build"); ("description", js "d"); ("prompt", js "p") ]));
  case_tail ();
  begin_case "subagent_unavailable";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_call ctx
    (call "sa3" "subagent"
       (jo [ ("agent", js "build"); ("description", js "d"); ("prompt", js "p") ]));
  case_tail ();
  begin_case "subagent_decode";
  cfg_policy := allow_all;
  cfg_subagent := true;
  let ctx = make_ctx () in
  run_call ctx (call "sad1" "subagent" (jo [ ("agent", js "build") ]));
  run_call ctx
    (call "sad2" "subagent"
       (jo
          [
            ("agent", js "build");
            ("description", js "d");
            ("prompt", js "p");
            ("sessionID", js "bad");
          ]));
  run_call ctx
    (call "sad3" "subagent"
       (jo
          [
            ("agent", js "build");
            ("description", js "d");
            ("prompt", js "p");
            ("model", js "");
            ("sessionID", js "");
          ]));
  run_call ctx (call "sad4" "subagent" (ja []));
  case_tail ();
  begin_case "websearch";
  cfg_policy := allow_all;
  cfg_websearch := true;
  web_q :=
    [
      hosted_ok "results here" (Some (ja [ js "r1" ])) (Some [ ("n", ji 1) ]);
      hosted_err "tool.execution" "search down" None;
    ];
  let ctx = make_ctx () in
  run_call ctx (call "ws1" "websearch" (jo [ ("query", js "ocaml") ]));
  run_call ctx (call "ws2" "websearch" (jo [ ("query", js "sla") ]));
  case_tail ();
  begin_case "websearch_unavailable";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_call ctx (call "ws3" "websearch" (jo [ ("query", js "ocaml") ]));
  case_tail ();
  begin_case "websearch_decode";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_call ctx (call "wsd1" "websearch" (jo []));
  run_call ctx (call "wsd2" "websearch" (jo [ ("query", ji 3) ]));
  run_call ctx (call "wsd3" "websearch" (ja []));
  case_tail ()

let case_webfetch_skill () =
  begin_case "webfetch";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_call ctx (call "wf1" "webfetch" (jo [ ("url", js "https://example.com") ]));
  run_call ctx
    (call "wf2" "webfetch"
       (jo [ ("url", js "https://example.com/a"); ("format", js "html"); ("timeout", jf 2.5) ]));
  run_call ctx
    (call "wf3" "webfetch"
       (jo [ ("url", js "https://example.com/b"); ("format", js "text"); ("timeout", ji 10) ]));
  run_call ctx (call "wf4" "webfetch" (jo [ ("url", js "https://FAIL.example.com") ]));
  case_tail ();
  begin_case "webfetch_decode";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_call ctx (call "wfd1" "webfetch" (jo []));
  run_call ctx (call "wfd2" "webfetch" (jo [ ("url", js "u"); ("format", js "xml") ]));
  run_call ctx (call "wfd3" "webfetch" (jo [ ("url", js "u"); ("timeout", js "soon") ]));
  case_tail ();
  begin_case "webfetch_full_codemode";
  cfg_policy := allow_all;
  cfg_full_codemode := true;
  let ctx = make_ctx () in
  run_call ctx (call "wf5" "webfetch" (jo [ ("url", js "https://example.com") ]));
  case_tail ();
  begin_case "skill";
  cfg_policy := allow_all;
  cfg_skill_resolve := true;
  skill_table :=
    [
      ( "virt",
        SFound
          {
            Instructions.id = "virt";
            name = "Virtual Skill";
            description = None;
            autoinvoke = None;
            path = "skill://virt/SKILL.md";
            content = "  virtual body  ";
            files =
              [
                ("SKILL.md", "m");
                ("b.md", "b");
                ("a.md", "a");
                ("c.md", "c");
              ];
            origin_server = None;
          } );
      ( "disk",
        SFound
          {
            Instructions.id = "disk";
            name = "Disk Skill";
            description = None;
            autoinvoke = None;
            path = "/skills/disk/SKILL.md";
            content = "disk body";
            files = [ ("z.md", "z"); ("SKILL.md", "m"); ("a.md", "a") ];
            origin_server = None;
          } );
      ("none1", SNone);
      ("err1", SErr "resolve blew up");
    ];
  let ctx = make_ctx () in
  run_call ctx (call "sk1" "skill" (jo [ ("id", js "virt") ]));
  run_call ctx (call "sk2" "skill" (jo [ ("id", js "disk") ]));
  run_call ctx (call "sk3" "skill" (jo [ ("id", js "none1") ]));
  run_call ctx (call "sk4" "skill" (jo [ ("id", js "err1") ]));
  run_call ctx (call "sk5" "skill" (jo [ ("id", js "missing") ]));
  case_tail ();
  begin_case "skill_no_resolve";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_call ctx (call "sk6" "skill" (jo [ ("id", js "virt") ]));
  run_call ctx (call "sk7" "skill" (jo []));
  case_tail ()

let case_wait_cancel () =
  begin_case "wait";
  cfg_policy := allow_all;
  cfg_wait := true;
  wait_q := [ Ok "job done"; Error "job failed" ];
  let ctx = make_ctx () in
  run_call ctx (call "wa1" "wait" (jo []));
  run_call ctx (call "wa2" "wait" (jo []));
  run_call ctx (call "wa3" "wait" (jo []));
  case_tail ();
  begin_case "wait_no_handler";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_call ctx (call "wa4" "wait" (jo []));
  run_call ctx (call "wa5" "wait" (ja []));
  case_tail ();
  begin_case "cancel";
  cfg_policy := allow_all;
  cfg_cancel := true;
  cancel_q := [ Ok "Cancelled a."; Error "cancel failed" ];
  let ctx = make_ctx () in
  run_call ctx (call "ca1" "cancel" (jo [ ("ids", ja [ js "a"; js "b"; js "a" ]) ]));
  run_call ctx (call "ca2" "cancel" (jo [ ("ids", ja [ js "x" ]) ]));
  case_tail ();
  begin_case "cancel_no_handler";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_call ctx (call "ca3" "cancel" (jo [ ("ids", ja [ js "a"; js "b"; js "a" ]) ]));
  case_tail ();
  begin_case "cancel_decode";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_call ctx (call "cad1" "cancel" (jo []));
  run_call ctx (call "cad2" "cancel" (jo [ ("ids", ja []) ]));
  run_call ctx (call "cad3" "cancel" (jo [ ("ids", ja [ ji 1 ]) ]));
  run_call ctx (call "cad4" "cancel" (jo [ ("ids", js "a") ]));
  case_tail ()

let env_ok content meta_j out_name out_status out_scope =
  {
    e_ok = true;
    e_content = content;
    e_meta_j = meta_j;
    e_out_name = out_name;
    e_out_status = out_status;
    e_out_scope = out_scope;
    e_err = "";
    e_err_meta = None;
    e_observe = false;
  }

let case_env () =
  begin_case "env_secret";
  cfg_policy := allow_all;
  cfg_env_secret := true;
  cfg_message_id := Some "msg7";
  env_q :=
    [
      {
        (env_ok "secret stored"
           (Json.Object [ ("stored", Json.Bool true) ])
           "API_KEY" "set" Tool_hooks.Env_secret.Project)
        with
        e_observe = true;
      };
      {
        e_ok = false;
        e_content = "";
        e_meta_j = Json.Object [];
        e_out_name = "";
        e_out_status = "";
        e_out_scope = Tool_hooks.Env_secret.Global;
        e_err = "user refused";
        e_err_meta = Some (Json.Object [ ("reason", Json.String "nope") ]);
        e_observe = false;
      };
      {
        e_ok = false;
        e_content = "";
        e_meta_j = Json.Object [];
        e_out_name = "";
        e_out_status = "";
        e_out_scope = Tool_hooks.Env_secret.Project;
        e_err = "plain failure";
        e_err_meta = Some (Json.String "not-object");
        e_observe = false;
      };
    ];
  let ctx = make_ctx () in
  run_call ctx
    (call "ev1" "request_secret"
       (jo [ ("name", js "API_KEY"); ("reason", js "need it"); ("scope", js "project") ]));
  run_call ctx (call "ev2" "request_secret" (jo [ ("name", js "TOKEN_X") ]));
  run_call ctx (call "ev3" "request_secret" (jo [ ("name", js "OTHER") ]));
  case_tail ();
  begin_case "env_no_handler";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_call ctx (call "ev4" "request_secret" (jo [ ("name", js "MY_SECRET") ]));
  case_tail ();
  begin_case "env_decode";
  cfg_policy := allow_all;
  cfg_env_secret := true;
  let ctx = make_ctx () in
  run_call ctx (call "evd1" "request_secret" (jo []));
  run_call ctx (call "evd2" "request_secret" (jo [ ("name", js "lower") ]));
  run_call ctx (call "evd3" "request_secret" (jo [ ("name", js "9BAD") ]));
  run_call ctx (call "evd4" "request_secret" (jo [ ("name", js "") ]));
  run_call ctx
    (call "evd5" "request_secret" (jo [ ("name", js "OK_NAME"); ("scope", js "weird") ]));
  run_call ctx
    (call "evd6" "request_secret" (jo [ ("name", js "OK_NAME"); ("reason", ji 1) ]));
  case_tail ();
  begin_case "env_scrub";
  cfg_policy := allow_all;
  cfg_redactor := Some [ ("API_KEY", "s3cr3t"); ("TOKEN", "tok123") ];
  let ctx = make_ctx () in
  run_call ctx (call "sc1" "read" (jo [ ("path", js "s3cr3t.txt") ]));
  run_call ctx (call "sc2" "read" (jo [ ("path", js "ERR:tok123 leaked") ]));
  run_call ctx
    (call "sc3" "write" (jo [ ("path", js "out.txt"); ("content", js "has s3cr3t inside") ]));
  case_tail ()

let case_media () =
  begin_case "media";
  cfg_policy := allow_all;
  cfg_media := true;
  media_q :=
    [
      media_ok "image made" (Some (jo [ ("url", js "file:///i.png") ]))
        (Some [ ("model", js "img-1") ]);
      media_err "model refused";
      {
        (media_ok "video made" None None) with
        m_leaf =
          Some
            {
              Permission.action = "media";
              resources = [ "prompt" ];
              save = Some [ "*" ];
              metadata = [ ("kind", js "video") ];
            };
      };
    ];
  let ctx = make_ctx () in
  run_call ctx (call "m1" "generate_image" (jo [ ("prompt", js "a cat") ]));
  run_call ctx
    (call "m2" "generate_image"
       (jo
          [
            ("prompt", js "a dog");
            ("images", ja [ js "a.png"; js "b.png" ]);
            ("aspect", js "16:9");
            ("resolution", js "hd");
            ("model", js "img-2");
            ("path", js "out.png");
          ]));
  run_call ctx
    (call "m3" "generate_video"
       (jo
          [
            ("prompt", js "waves");
            ("start", js "s.png");
            ("end", js "e.png");
            ("references", ja [ js "r1" ]);
            ("duration", ji 8);
            ("sound", jb true);
          ]));
  case_tail ();
  begin_case "media_no_handler";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_call ctx (call "m4" "generate_image" (jo [ ("prompt", js "x") ]));
  run_call ctx (call "m5" "generate_video" (jo [ ("prompt", js "x") ]));
  case_tail ();
  begin_case "media_decode";
  cfg_policy := allow_all;
  cfg_media := true;
  let ctx = make_ctx () in
  run_call ctx (call "md1" "generate_image" (jo []));
  run_call ctx (call "md2" "generate_image" (jo [ ("prompt", js "") ]));
  run_call ctx (call "md3" "generate_image" (jo [ ("prompt", ji 3) ]));
  run_call ctx
    (call "md4" "generate_image"
       (jo [ ("prompt", js "x"); ("images", ja (List.init 17 (fun _ -> js "i"))) ]));
  run_call ctx
    (call "md5" "generate_image" (jo [ ("prompt", js "x"); ("images", ja [ ji 1 ]) ]));
  run_call ctx
    (call "md6" "generate_video" (jo [ ("prompt", js "x"); ("duration", ji 0) ]));
  run_call ctx
    (call "md7" "generate_video" (jo [ ("prompt", js "x"); ("duration", jf 2.5) ]));
  run_call ctx
    (call "md8" "generate_video" (jo [ ("prompt", js "x"); ("duration", jf 4.0) ]));
  run_call ctx
    (call "md9" "generate_video" (jo [ ("prompt", js "x"); ("sound", js "yes") ]));
  run_call ctx
    (call "md10" "generate_video" (jo [ ("prompt", js "x"); ("start", js "") ]));
  run_call ctx (call "md11" "generate_image" (ja []));
  case_tail ()

let case_cd_classify () =
  begin_case "cd";
  cfg_policy := allow_all;
  cfg_cd := true;
  cd_q :=
    [
      cd_ok "moved" (Some (jo [ ("cwd", js "/tmp") ])) (Some [ ("ok", jb true) ]);
      cd_err "cannot move";
      {
        (cd_ok "moved2" None None) with
        c_auth =
          Some
            ( "external_directory",
              [ "/tmp" ],
              Some [ "*" ],
              [ ("path", js "/tmp") ] );
      };
    ];
  let ctx = make_ctx () in
  run_call ctx (call "cd1" "cd" (jo [ ("path", js "/tmp") ]));
  run_call ctx (call "cd2" "cd" (jo [ ("path", jnull) ]));
  run_call ctx (call "cd3" "cd" (jo [ ("path", js "  /var  ") ]));
  run_call ctx (call "cd4" "cd" (jo [ ("path", js "   ") ]));
  case_tail ();
  begin_case "cd_no_handler";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_call ctx (call "cd5" "cd" (jo [ ("path", js "/tmp") ]));
  run_call ctx (call "cd6" "cd" (jo [ ("path", jnull) ]));
  case_tail ();
  begin_case "cd_decode";
  cfg_policy := allow_all;
  cfg_cd := true;
  let ctx = make_ctx () in
  run_call ctx (call "cdd1" "cd" (jo []));
  run_call ctx (call "cdd2" "cd" (jo [ ("path", ji 3) ]));
  run_call ctx (call "cdd3" "cd" (ja []));
  case_tail ();
  begin_case "classify";
  cfg_policy := allow_all;
  cfg_classify := true;
  cls_q :=
    [
      hosted_ok "classified" (Some (jo [ ("label", js "ok") ])) None;
      hosted_err "tool.execution" "classifier down" None;
    ];
  let ctx = make_ctx () in
  run_call ctx
    (call "cl1" "classify"
       (jo
          [
            ("input", js "some text");
            ( "questions",
              ja
                [
                  jo
                    [
                      ("type", js "choice");
                      ("name", js "mood");
                      ("instructions", js "pick");
                      ( "choices",
                        ja
                          [
                            jo
                              [
                                ("value", js "happy");
                                ("description", js "good");
                                ("extra", js "drop");
                              ];
                            jo [ ("value", ji 3); ("description", js "three") ];
                            jo [ ("value", jf 2.5); ("description", js "two point five") ];
                          ] );
                    ];
                  jo
                    [
                      ("type", js "score");
                      ("name", js "quality");
                      ( "levels",
                        ja
                          [
                            jo [ ("label", js "low"); ("description", js "l") ];
                            jo [ ("label", js "high"); ("description", js "h"); ("junk", ji 1) ];
                          ] );
                    ];
                ] );
            ("model", js "cls-1");
          ]));
  run_call ctx
    (call "cl2" "classify"
       (jo
          [
            ( "input",
              ja
                [
                  jo [ ("type", js "text"); ("text", js "hello"); ("drop", ji 1) ];
                  jo [ ("type", js "json"); ("value", jo [ ("a", ji 1) ]) ];
                ] );
            ( "questions",
              ja
                [
                  jo
                    [
                      ("type", js "choice");
                      ("name", js "yn");
                      ("choices", ja [ jo [ ("value", jb true) ] ]);
                    ];
                ] );
          ]));
  case_tail ();
  begin_case "classify_no_handler";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_call ctx
    (call "cl3" "classify"
       (jo
          [
            ("input", js "x");
            ( "questions",
              ja
                [
                  jo
                    [
                      ("type", js "choice");
                      ("name", js "q");
                      ("choices", ja [ jo [ ("value", js "a") ] ]);
                    ];
                ] );
          ]));
  case_tail ();
  begin_case "classify_decode";
  cfg_policy := allow_all;
  cfg_classify := true;
  let ctx = make_ctx () in
  run_call ctx (call "cld1" "classify" (jo []));
  run_call ctx (call "cld2" "classify" (jo [ ("input", ja []) ]));
  run_call ctx (call "cld3" "classify" (jo [ ("input", ji 3) ]));
  run_call ctx
    (call "cld4" "classify" (jo [ ("input", js "x"); ("questions", ja []) ]));
  run_call ctx
    (call "cld5" "classify"
       (jo [ ("input", js "x"); ("questions", ja [ jo [ ("type", js "bogus") ] ]) ]));
  run_call ctx
    (call "cld6" "classify"
       (jo
          [
            ("input", js "x");
            ("model", ji 3);
            ( "questions",
              ja
                [
                  jo
                    [
                      ("type", js "choice");
                      ("name", js "q");
                      ("choices", ja [ jo [ ("value", js "a") ] ]);
                    ];
                ] );
          ]));
  run_call ctx (call "cld7" "classify" (ja []));
  case_tail ()

let case_namespace () =
  begin_case "namespace";
  cfg_policy := allow_all;
  cfg_namespace := true;
  ns_q :=
    [
      ns_ok "renamed" (Some (jo [ ("title", js "New") ])) None;
      {
        (ns_ok "artifact text" None (Some [ ("id", js "art1") ])) with
        n_publish =
          Some
            {
              Permission.provider = "host";
              destination = "dest";
              visibility = "public";
              title = "My Artifact";
            };
        n_pending =
          Some
            [
              Message.ToolText { text = "pending text" };
              Message.ToolFile { uri = "file:///a"; mime = "text/plain"; name = None };
            ];
      };
      ns_ok "copied" None None;
      ns_err "copy failed";
    ];
  let ctx = make_ctx () in
  run_call ctx (call "ns1" "opencode_session_rename" (jo [ ("title", js "New") ]));
  run_call ctx (call "ns2" "opencode_artifact_create" (jo [ ("title", js "My Artifact") ]));
  run_call ctx (call "ns3" "machine_copy" (jo [ ("from", js "a"); ("to", js "b") ]));
  run_call ctx (call "ns4" "machine_copy" (jo [ ("from", js "a"); ("to", js "c") ]));
  case_tail ();
  begin_case "namespace_no_handler";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_call ctx (call "ns5" "opencode_session_rename" (jo []));
  case_tail ();
  begin_case "namespace_decode_validate";
  cfg_policy := allow_all;
  cfg_namespace := true;
  let ctx = make_ctx () in
  run_call ctx (call "nsd1" "machine_copy" (jo [ ("decode_err", jb true) ]));
  run_call ctx (call "nsd2" "machine_copy" (ja []));
  run_call ctx (call "nsd3" "machine_copy" (jo [ ("to", js "SELF") ]));
  case_tail ();
  begin_case "namespace_raises";
  cfg_policy := allow_all;
  cfg_namespace := true;
  ns_q :=
    [
      { (ns_ok "" None None) with n_raise = 1; n_raise_msg = "ENOENT" };
      { (ns_ok "" None None) with n_raise = 1; n_raise_msg = "EACCES" };
      { (ns_ok "" None None) with n_raise = 2; n_raise_msg = "disk gone" };
      { (ns_ok "" None None) with n_raise = 3; n_raise_msg = "kaboom" };
      { (ns_ok "" None None) with n_raise = 4; n_raise_msg = "bad arg" };
      { (ns_ok "" None None) with n_raise = 5 };
      { (ns_ok "" None None) with n_raise = 6 };
    ];
  let ctx = make_ctx () in
  run_call ctx (call "nr1" "machine_copy" (jo []));
  run_call ctx (call "nr2" "machine_copy" (jo []));
  run_call ctx (call "nr3" "machine_copy" (jo []));
  run_call ctx (call "nr4" "machine_copy" (jo []));
  run_call ctx (call "nr5" "machine_copy" (jo []));
  run_call ctx (call "nr6" "machine_copy" (jo []));
  run_call ctx (call "nr7" "machine_copy" (jo []));
  case_tail ();
  begin_case "namespace_leaf_decline";
  cfg_policy := [ rule "media" "*" Permission.Deny ];
  cfg_namespace := true;
  ns_q :=
    [
      {
        (ns_ok "never" None None) with
        n_leaf =
          Some
            {
              Permission.action = "media";
              resources = [ "x" ];
              save = None;
              metadata = [];
            };
      };
    ];
  let ctx = make_ctx () in
  run_call ctx (call "nl1" "machine_copy" (jo []));
  case_tail ()

let case_special () =
  begin_case "structured";
  cfg_policy := allow_all;
  cfg_structured := true;
  structured_q := [ Ok "{\"answer\":1}"; Error "schema mismatch" ];
  let ctx = make_ctx () in
  run_call ctx (call "st1" "structured_output" (jo [ ("answer", ji 1) ]));
  run_call ctx (call "st2" "structured_output" (jo [ ("answer", js "x") ]));
  case_tail ();
  begin_case "structured_codemode";
  cfg_policy := allow_all;
  cfg_structured := true;
  cfg_codemode := true;
  let ctx = make_ctx () in
  run_call ctx (call "st3" "structured_output" (jo []));
  case_tail ();
  begin_case "structured_no_handler";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_call ctx (call "st4" "structured_output" (jo []));
  case_tail ();
  begin_case "execute_hook";
  cfg_policy := allow_all;
  cfg_hook := true;
  hook_q :=
    [
      {
        k_kind = 0;
        k_parts = [ Message.ToolText { text = "hooked" } ];
        k_meta = Some [ ("h", jb true) ];
        k_output = Some (js "out");
        k_fail_type = "";
        k_fail_msg = "";
      };
      {
        k_kind = 1;
        k_parts = [];
        k_meta = None;
        k_output = None;
        k_fail_type = "unknown";
        k_fail_msg = "hook failed";
      };
      {
        k_kind = 2;
        k_parts = [];
        k_meta = None;
        k_output = None;
        k_fail_type = "";
        k_fail_msg = "";
      };
    ];
  let ctx = make_ctx () in
  run_call ctx (call "ex1" "execute" (jo [ ("code", js "1+1") ]));
  run_call ctx (call "ex2" "execute" (jo []));
  run_call ctx (call "ex3" "execute" (jo []));
  case_tail ();
  begin_case "execute_no_hook";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_call ctx (call "ex4" "execute" (jo []));
  case_tail ();
  begin_case "simulated";
  cfg_policy := allow_all;
  cfg_simulated_tools := [ ("faketool", "fake") ];
  cfg_simulated := true;
  sim_q :=
    [
      sim_ok
        [ Message.ToolText { text = "sim result" } ]
        (Some (ji 42)) (Some [ ("sim", jb true) ]);
      sim_err "sim failed";
    ];
  let ctx = make_ctx () in
  run_call ctx (call "sm1" "faketool" (jo [ ("x", ji 1) ]));
  run_call ctx (call "sm2" "faketool" (jo []));
  case_tail ();
  begin_case "simulated_no_handler";
  cfg_policy := allow_all;
  cfg_simulated_tools := [ ("faketool", "fake") ];
  let ctx = make_ctx () in
  run_call ctx (call "sm3" "faketool" (jo []));
  case_tail ();
  begin_case "unknown_tool";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_call ctx (call "u1" "nosuchtool" (jo []));
  run_call ctx (call_pe "u2" "read" (jo [ ("path", js "a.txt") ]));
  case_tail ();
  begin_case "last_step";
  cfg_policy := allow_all;
  cfg_last_step := true;
  cfg_ends_turn := Some "todowrite";
  let ctx = make_ctx () in
  run_call ctx (call "ls1" "read" (jo [ ("path", js "a.txt") ]));
  run_call ctx (call "ls2" "todowrite" (todo_input []));
  case_tail ()

let case_calls () =
  begin_case "calls_empty_single";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_calls ctx [];
  run_calls ctx [ call "c1" "read" (jo [ ("path", js "a.txt") ]) ];
  case_tail ();
  begin_case "calls_multi";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_calls ctx
    [
      call "m1" "read" (jo [ ("path", js "a.txt") ]);
      call "m2" "glob" (jo [ ("pattern", js "*.ml") ]);
      call "m3" "read" (jo [ ("path", js "ERR:x") ]);
    ];
  case_tail ();
  begin_case "calls_decline_flip";
  cfg_policy := allow_all;
  cfg_question := true;
  question_q := [ Tool_task.Question.Cancelled None ];
  let ctx = make_ctx () in
  run_calls ctx
    [
      call "d1" "question" question_input;
      call "d2" "read" (jo [ ("path", js "SLOWa.txt"); ("limit", ji 0) ]);
      call "d3" "read" (jo [ ("path", js "SLOWb.txt") ]);
    ];
  case_tail ();
  begin_case "calls_with";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  let executor spec (c : Tool_loop.call) =
    let duration, action = List.assoc c.id spec in
    Thread.delay (float_of_int duration *. 0.02);
    match action with
    | `Text text ->
        Tool_loop.settle c
          (Tool_loop.Completed
             {
               content = [ Message.ToolText { text } ];
               metadata = None;
               output = None;
             })
    | `Fail (type_, message) -> Tool_loop.failed c type_ message
    | `Declined -> Tool_loop.settle c Tool_loop.Declined
    | `RaiseFailure message -> raise (Failure message)
    | `RaiseInvalid message -> raise (Invalid_argument message)
  in
  let run_with spec calls =
    let settled = Tool_loop.execute_calls_with (executor spec) calls in
    List.iter (print_settled ~show_times:(List.length calls <= 1)) settled
  in
  run_with
    [ ("w1", (1, `Text "first")); ("w2", (3, `Text "second")); ("w3", (2, `Fail ("unknown", "bad"))) ]
    [ call "w1" "read" (jo []); call "w2" "read" (jo []); call "w3" "read" (jo []) ];
  run_with
    [ ("w4", (50, `Declined)); ("w5", (1, `Text "early")); ("w6", (60, `Text "late")); ("w7", (70, `Declined)) ]
    [
      call "w4" "read" (jo []);
      call "w5" "read" (jo []);
      call "w6" "read" (jo []);
      call "w7" "read" (jo []);
    ];
  run_with
    [ ("w8", (1, `RaiseFailure "bang")); ("w9", (2, `RaiseInvalid "nope")) ]
    [ call "w8" "read" (jo []); call "w9" "read" (jo []) ];
  run_with [ ("w10", (1, `Text "solo")) ] [ call "w10" "read" (jo []) ];
  run_with [] [];
  case_tail ()

let case_bound () =
  begin_case "bound";
  cfg_policy := allow_all;
  cfg_tool_output := Some (2, 20);
  let ctx = make_ctx () in
  let long_call = call "b1" "read" (jo [ ("path", js "a.txt") ]) in
  let settled =
    Tool_loop.settle long_call
      (Tool_loop.Completed
         {
           content =
             [
               Message.ToolFile { uri = "file:///f"; mime = "text/plain"; name = None };
               Message.ToolText { text = "line1\nline2\nline3\nline4" };
               Message.ToolText { text = "extra text" };
             ];
           metadata = Some [ ("keep", ji 1) ];
           output = Some (js "out");
         })
  in
  print_settled (Tool_loop.bound_outcome ctx settled);
  let short =
    Tool_loop.settle (call "b2" "read" (jo []))
      (Tool_loop.Completed
         {
           content = [ Message.ToolText { text = "short" } ];
           metadata = None;
           output = None;
         })
  in
  print_settled (Tool_loop.bound_outcome ctx short);
  let already =
    Tool_loop.settle (call "b3" "read" (jo []))
      (Tool_loop.Completed
         {
           content = [ Message.ToolText { text = "line1\nline2\nline3" } ];
           metadata = Some [ ("truncated", jb true) ];
           output = None;
         })
  in
  print_settled (Tool_loop.bound_outcome ctx already);
  let failed_long =
    Tool_loop.failed_with_metadata (call "b4" "read" (jo [])) "unknown"
      "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaa bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"
      (Some [ ("em", js "v") ])
  in
  print_settled (Tool_loop.bound_outcome ctx failed_long);
  let declined = Tool_loop.settle (call "b5" "read" (jo [])) Tool_loop.Declined in
  print_settled (Tool_loop.bound_outcome ctx declined);
  case_tail ();
  begin_case "bound_no_tool_output";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  print_settled (Tool_loop.bound_outcome ctx short);
  case_tail ()

let case_settle_turn () =
  begin_case "settle_turn";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  let turn =
    turn_result
      [
        ac_text "thinking";
        ac_reasoning "reasoning";
        ac_tool_running "t1" "read" [ ("path", js "a.txt") ] None;
        ac_tool_running "t2" "read" [ ("path", js "hosted.txt") ] (Some true);
        ac_tool_streaming "t3" "glob" "{\"pattern\":" None;
        ac_compaction;
      ]
      Turn.Tool_calls
      [ ("bad1", "read", "{not json") ]
  in
  print_step (Tool_loop.settle_turn ctx turn);
  case_tail ();
  begin_case "settle_turn_length";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  let long_raw = String.make 2100 'x' in
  let turn =
    turn_result
      [ ac_tool_streaming "t4" "shell" long_raw None ]
      Turn.Length
      [ ("bad2", "shell", long_raw) ]
  in
  print_step (Tool_loop.settle_turn ctx turn);
  case_tail ();
  begin_case "settle_turn_empty";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  print_step (Tool_loop.settle_turn ctx (turn_result [ ac_text "done" ] Turn.Stop []));
  case_tail ();
  begin_case "settle_turn_ends";
  cfg_policy := allow_all;
  cfg_ends_turn := Some "todowrite";
  let ctx = make_ctx () in
  let turn =
    turn_result
      [
        ac_tool_running "t5" "todowrite" [ ("todos", ja []) ] None;
        ac_tool_running "t6" "read" [ ("path", js "a.txt") ] None;
      ]
      Turn.Tool_calls []
  in
  print_step (Tool_loop.settle_turn ctx turn);
  case_tail ();
  begin_case "settle_turn_declined";
  cfg_policy := allow_all;
  cfg_question := true;
  question_q := [ Tool_task.Question.Cancelled None ];
  let ctx = make_ctx () in
  let turn =
    turn_result
      [
        ac_tool_running "t7" "question"
          [ ("questions", ja [ jo [ ("question", js "Q?"); ("header", js "H"); ("options", ja [ jo [ ("label", js "A"); ("description", js "a") ] ]) ] ]) ]
          None;
      ]
      Turn.Tool_calls []
  in
  print_step (Tool_loop.settle_turn ctx turn);
  case_tail ();
  begin_case "calls_of_turn";
  cfg_policy := allow_all;
  let _ctx = make_ctx () in
  let turn =
    turn_result
      [
        ac_tool_running "c1" "read" [ ("path", js "a") ] (Some true);
        ac_tool_running "c2" "glob" [ ("pattern", js "x") ] (Some false);
        ac_tool_streaming "c3" "grep" "{" None;
        ac_text "hi";
      ]
      Turn.Tool_calls []
  in
  List.iter
    (fun (c : Tool_loop.call) ->
      print_endline
        ("call id=" ^ esc c.id ^ " name=" ^ esc c.name ^ " pe="
        ^ bool_text c.provider_executed ^ " input=" ^ show_json c.input))
    (Tool_loop.calls_of_turn turn);
  case_tail ()

let case_run_loop () =
  begin_case "run_loop_done";
  cfg_policy := allow_all;
  next_q :=
    [
      Ok
        (turn_result
           [ ac_tool_running "l1" "read" [ ("path", js "a.txt") ] None ]
           Turn.Tool_calls []);
      Ok (turn_result [ ac_text "all done" ] Turn.Stop []);
    ];
  let ctx = make_ctx () in
  run_loop_case ctx;
  case_tail ();
  begin_case "run_loop_error";
  cfg_policy := allow_all;
  next_q :=
    [
      Ok
        (turn_result
           [ ac_tool_running "l2" "read" [ ("path", js "a.txt") ] None ]
           Turn.Tool_calls []);
      Error "provider exploded";
    ];
  let ctx = make_ctx () in
  run_loop_case ctx;
  case_tail ();
  begin_case "run_loop_declined";
  cfg_policy := allow_all;
  cfg_question := true;
  question_q := [ Tool_task.Question.Cancelled None ];
  next_q :=
    [
      Ok
        (turn_result
           [
             ac_tool_running "l3" "question"
               [ ("questions", ja [ jo [ ("question", js "Q?"); ("header", js "H"); ("options", ja [ jo [ ("label", js "A"); ("description", js "a") ] ]) ] ]) ]
               None;
           ]
           Turn.Tool_calls []);
    ];
  let ctx = make_ctx () in
  run_loop_case ctx;
  case_tail ();
  begin_case "run_loop_max_steps";
  cfg_policy := allow_all;
  next_q :=
    [
      Ok
        (turn_result
           [ ac_tool_running "l4" "read" [ ("path", js "a.txt") ] None ]
           Turn.Tool_calls []);
      Ok
        (turn_result
           [ ac_tool_running "l5" "read" [ ("path", js "b.txt") ] None ]
           Turn.Tool_calls []);
      Ok (turn_result [ ac_text "never" ] Turn.Stop []);
    ];
  let ctx = make_ctx () in
  run_loop_case ~max_steps:2 ctx;
  case_tail ();
  begin_case "run_loop_ends_turn";
  cfg_policy := allow_all;
  cfg_ends_turn := Some "todowrite";
  next_q :=
    [
      Ok
        (turn_result
           [ ac_tool_running "l6" "todowrite" [ ("todos", ja []) ] None ]
           Turn.Tool_calls []);
    ];
  let ctx = make_ctx () in
  run_loop_case ctx;
  case_tail ();
  begin_case "run_loop_exhausted";
  cfg_policy := allow_all;
  let ctx = make_ctx () in
  run_loop_case ctx;
  case_tail ()

let () =
  case_registry ();
  case_pure ();
  case_settle ();
  case_auth ();
  case_read ();
  case_files ();
  case_shell ();
  case_question ();
  case_todo ();
  case_subagent_web ();
  case_webfetch_skill ();
  case_wait_cancel ();
  case_env ();
  case_media ();
  case_cd_classify ();
  case_namespace ();
  case_special ();
  case_calls ();
  case_bound ();
  case_settle_turn ();
  case_run_loop ()
