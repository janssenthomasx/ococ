(* Oracle driver for compaction_exec differential: runs the real
   lib/compaction_exec.ml against the stub modules in this
   directory, mirroring compaction_exec_harness.sla scenario by
   scenario with identical normalized output. *)

(* ---- renders (mirror the SLA ce_* renders) ---- *)

let quote s =
  let buf = Buffer.create (String.length s + 2) in
  Buffer.add_char buf '"';
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 32 || Char.code c >= 127 ->
          Buffer.add_string buf (Printf.sprintf "\\%03d" (Char.code c))
      | c -> Buffer.add_char buf c)
    s;
  Buffer.add_char buf '"';
  Buffer.contents buf

let hex64f f = Printf.sprintf "%016Lx" (Int64.bits_of_float f)

let bool_str b = if b then "true" else "false"

let opt_str = function Some s -> s | None -> "-"

let opt_quote = function Some s -> quote s | None -> "-"

let opt_int = function Some n -> string_of_int n | None -> "-"

let opt_int64 = function Some n -> Int64.to_string n | None -> "-"

let opt_bits = function Some f -> hex64f f | None -> "-"

let tokens_render (t : Message.tokens) =
  hex64f t.input ^ "," ^ hex64f t.output ^ "," ^ hex64f t.reasoning ^ ","
  ^ hex64f t.cache_read ^ "," ^ hex64f t.cache_write

let opt_tokens_render = function Some t -> tokens_render t | None -> "-"

let error_render (e : Message.error) =
  "err=" ^ e.type_ ^ "|" ^ quote e.message ^ "|" ^ opt_int e.status ^ "|"
  ^ opt_int e.retryAfterMs

let opt_error_render = function Some e -> error_render e | None -> "-"

let model_render (m : Message.model_ref) =
  m.providerID ^ "/" ^ m.id
  ^ (match m.variant with Some v -> "#" ^ v | None -> "")

let opt_model_render = function Some m -> model_render m | None -> "-"

let rec json_render = function
  | Message.Null -> "null"
  | Message.Bool b -> bool_str b
  | Message.Int n -> string_of_int n
  | Message.Float f -> "F" ^ hex64f f
  | Message.String s -> quote s
  | Message.Array items ->
      "[" ^ String.concat "," (List.map json_render items) ^ "]"
  | Message.Object fields ->
      "{"
      ^ String.concat ","
          (List.map (fun (k, v) -> quote k ^ ":" ^ json_render v) fields)
      ^ "}"

let fields_render fields = json_render (Message.Object fields)

let opt_fields_render = function Some f -> fields_render f | None -> "-"

let opt_native_render = function
  | Some items -> json_render (Message.Array items)
  | None -> "-"

let assistant_text content =
  content
  |> List.filter_map (function
       | Message.Text { text; _ } -> Some text
       | _ -> None)
  |> String.concat ""

let status_render = function
  | Message.Compaction_running { summary } -> "running:" ^ quote summary
  | Message.Compaction_completed c ->
      "completed:" ^ quote c.summary ^ " model=" ^ opt_model_render c.model
      ^ " cred=" ^ opt_str c.credentialID ^ " native="
      ^ opt_native_render c.native_messages ^ " cost=" ^ opt_bits c.cost
      ^ " tokens=" ^ opt_tokens_render c.tokens
  | Message.Compaction_failed f ->
      "failed:" ^ error_render f.error ^ " cost=" ^ opt_bits f.cost
      ^ " tokens=" ^ opt_tokens_render f.tokens

let kind_str = function
  | Message.User _ -> "user"
  | Message.Assistant _ -> "assistant"
  | Message.System _ -> "system"
  | Message.Synthetic _ -> "synthetic"
  | Message.AgentSelected _ -> "agent-switched"
  | Message.ModelSelected _ -> "model-switched"
  | Message.Idle _ -> "idle"
  | Message.Compaction _ -> "compaction"
  | Message.LocationSwitched _ -> "location-switched"
  | Message.Skill _ -> "skill"
  | Message.Shell _ -> "shell"

let body_render = function
  | Message.User u -> quote u.text
  | Message.Assistant a -> quote (assistant_text a.content)
  | Message.System s -> quote s.text
  | Message.Synthetic s -> quote s.text
  | Message.AgentSelected a -> quote a.agent
  | Message.ModelSelected m -> quote (model_render m.model)
  | Message.Idle i -> quote i.outcome
  | Message.Compaction c -> status_render c.status
  | Message.LocationSwitched l -> quote l.location.directory
  | Message.Skill s -> quote s.text
  | Message.Shell s -> quote s.command

let msg_render m = Message.id m ^ "/" ^ kind_str m ^ "/" ^ body_render m

let msgs_render ms = "[" ^ String.concat "," (List.map msg_render ms) ^ "]"

let outcome_render = function
  | Compaction_exec.Completed { summary } ->
      "Completed summary=" ^ quote summary
  | Compaction_exec.Failed e -> "Failed " ^ error_render e
  | Compaction_exec.Skipped -> "Skipped"
  | Compaction_exec.Nothing_to_compact -> "Nothing_to_compact"

let recorded_render (r : Session_usage.recorded) =
  tokens_render r.tokens ^ "/" ^ hex64f r.cost

let held_result_render = function
  | None -> "pending"
  | Some (Ok (hr : Compaction_exec.held_result)) ->
      "ok " ^ quote hr.summary ^ " meta=" ^ fields_render hr.metadata
  | Some (Error e) -> "err " ^ error_render e

let window_render (w : Compaction_exec.idle_window) =
  w.id ^ "," ^ Int64.to_string w.start ^ "," ^ Int64.to_string w.expires

let opt_window_render = function Some w -> window_render w | None -> "-"

let pending_render = function
  | None -> "-"
  | Some Session_runner.Promotable_input -> "input"
  | Some Session_runner.Promotable_steer -> "steer"

let inbox_kind_render = function
  | Session_runner.User -> "user"
  | Session_runner.Synthetic -> "synthetic"
  | Session_runner.Compaction -> "compaction"
  | Session_runner.Move -> "move"

let delivery_render = function
  | Session_runner.Steer -> "steer"
  | Session_runner.Queue -> "queue"

let split_render = function
  | None -> "has=false keep=- kept=\"\""
  | Some (s : Compaction.split) ->
      "has=true keep=" ^ opt_str s.keep_id ^ " kept=" ^ quote s.kept_text

(* ---- driver state ---- *)

type call = {
  kind : int;
  text : string;
  usage : Session_usage.recorded option;
  error : Session_runner.provider_error;
  raise_msg : string;
  deltas : string list;
  native_messages : Message.json list;
  reenter : int;
  swap : int;
  swap_idx : int;
  bg_set : int;
}

type model_row = {
  model : Message.model_ref;
  limit : Compaction.limit;
  native : bool;
  cache_ttl : string option;
  credential : string option;
}

type session_row = {
  sid : string;
  model : Message.model_ref option;
  system : string list;
  tools : string list;
}

type timer_track = {
  tsid : string;
  twindow : Compaction_exec.idle_window;
  tmodel : Message.model_ref option;
  tloc_dir : string;
  tloc_ws : string option;
  tcancelled : bool ref;
  tfired : bool ref;
  tarm_now : int64;
  tarm_real : float;
}

let trace_rev : string list ref = ref []
let store_ref = ref (Session_store.create ())
let deep_ref = ref (Session_deep.create ())
let exec_t : Compaction_exec.t option ref = ref None
let settings_ref = ref Compaction.default_settings
let jobs_ref = ref false
let idle_ref = ref false
let has_stream_ref = ref false
let classify_mode_ref = ref 0
let classify_table_ref : (string * bool) list ref = ref []
let model_table_ref : model_row list ref = ref []
let session_table_ref : session_row list ref = ref []
let background_items_ref : Message.json list ref = ref []
let bg_sets_ref : Message.json list list ref = ref []
let output_cap_ref = ref (Hashtbl.create 8)
let publish_raise_at = ref (-1)
let publish_count = ref 0
let persist_raise_at = ref (-1)
let persist_count = ref 0
let exn_str : string option ref = ref None
let summarize_script : call list ref = ref []
let stream_script : call list ref = ref []
let native_script : call list ref = ref []
let summarize_idx = ref 0
let stream_idx = ref 0
let native_idx = ref 0
let hook_script : int option list ref = ref []
let hook_pushed = ref 0
let flatten_pushed = ref 0
let jitter_pushed = ref 0
let swap_sessions_ref : Session.t list ref = ref []
let session_order : string list ref = ref []
let gen_table : (string, int64) Hashtbl.t = Hashtbl.create 16
let gen_counter = ref 0L
let held_arena : (string * Compaction_exec.precomputed) list ref = ref []
let active_order : string list ref = ref []
let deep_active_order : string list ref = ref []
let revert_order : string list ref = ref []
let timers_tracked : timer_track list ref = ref []
let caps_order : string list ref = ref []
let nw_tracked : (string * Message.t list ref) list ref = ref []

let trace s = trace_rev := s :: !trace_rev

let shell_hash id =
  let acc = ref 0L in
  for i = 0 to String.length id - 1 do
    acc := Int64.add !acc (Int64.of_int (Char.code id.[i]));
    acc := Int64.add (Int64.mul !acc 31L) (Int64.of_int i)
  done;
  !acc

let model_eq (a : Message.model_ref) (b : Message.model_ref) =
  a.id = b.id && a.providerID = b.providerID && a.variant = b.variant

let find_model_row m =
  List.find_opt (fun (row : model_row) -> model_eq row.model m) !model_table_ref

let find_session_row sid =
  List.find_opt (fun row -> row.sid = sid) !session_table_ref

let event_line = function
  | Compaction_exec.Inbox_delivered { session_id; inbox_id } ->
      "ev inbox_delivered sid=" ^ session_id ^ " inbox=" ^ inbox_id
  | Compaction_exec.Compaction_started { session_id; reason; input_id } ->
      "ev started sid=" ^ session_id ^ " reason=" ^ reason ^ " input="
      ^ opt_str input_id
  | Compaction_exec.Compaction_delta { session_id; text } ->
      "ev delta sid=" ^ session_id ^ " text=" ^ quote text
  | Compaction_exec.Compaction_ended
      { session_id; reason; summary; model; credential_id; native_messages;
        cost; tokens } ->
      "ev ended sid=" ^ session_id ^ " reason=" ^ reason ^ " summary="
      ^ quote summary ^ " model=" ^ opt_model_render model ^ " cred="
      ^ opt_str credential_id ^ " native=" ^ opt_native_render native_messages
      ^ " cost=" ^ opt_bits cost ^ " tokens=" ^ opt_tokens_render tokens
  | Compaction_exec.Compaction_failed { session_id; reason; input_id; error } ->
      "ev failed sid=" ^ session_id ^ " reason=" ^ reason ^ " input="
      ^ opt_str input_id ^ " " ^ error_render error

let publish ev =
  let count = !publish_count in
  publish_count := count + 1;
  if !publish_raise_at = count then raise (Failure "publish boom");
  trace (event_line ev)

let persist (session : Session.t) =
  let count = !persist_count in
  persist_count := count + 1;
  if !persist_raise_at = count then raise (Failure "persist boom");
  trace
    ("persist sid=" ^ session.Session.id ^ " msgs="
    ^ string_of_int (Session.count session)
    ^ " upd=" ^ Int64.to_string session.Session.time_updated)

let clear_media sid = trace ("clear_media sid=" ^ sid)

let exhausted_call () =
  {
    kind = 1;
    text = "";
    usage = None;
    error =
      Session_runner.provider_error
        { Message.type_ = "unknown"; message = "script-exhausted";
          status = None; retryAfterMs = None };
    raise_msg = "";
    deltas = [];
    native_messages = [];
    reenter = 0;
    swap = 0;
    swap_idx = -1;
    bg_set = -1;
  }

let pop_call script idx =
  match !script with
  | [] ->
      trace "call-exhausted";
      exhausted_call ()
  | c :: rest ->
      script := rest;
      incr idx;
      c

let rec ensure_t () =
  match !exec_t with
  | Some t -> t
  | None ->
      let t =
        Compaction_exec.create ~deep:!deep_ref ~store:!store_ref
          ~ops:(build_ops ())
      in
      exec_t := Some t;
      t

and rebuild_t () =
  match !exec_t with
  | None -> ()
  | Some old ->
      let t =
        Compaction_exec.create ~deep:!deep_ref ~store:!store_ref
          ~ops:(build_ops ())
      in
      Hashtbl.iter (Hashtbl.replace t.active) old.active;
      Hashtbl.iter (Hashtbl.replace t.precomputed) old.precomputed;
      Hashtbl.iter (Hashtbl.replace t.timers) old.timers;
      exec_t := Some t

and sync_held () =
  let t = ensure_t () in
  Hashtbl.iter
    (fun sid held ->
      if not (List.exists (fun (_, h) -> h == held) !held_arena) then
        held_arena := !held_arena @ [ (sid, held) ])
    t.precomputed

and apply_effects sid call =
  if call.bg_set >= 0 && call.bg_set < List.length !bg_sets_ref then
    background_items_ref := List.nth !bg_sets_ref call.bg_set;
  (match call.reenter with
   | 1 ->
       Compaction_exec.wake (ensure_t ()) ~session_id:sid
         ~promotable:Session_runner.Promotable_input ()
   | 2 ->
       Compaction_exec.wake (ensure_t ()) ~session_id:sid
         ~promotable:Session_runner.Promotable_steer ()
   | 3 ->
       let outcome =
         Compaction_exec.auto (ensure_t ()) ~session_id:sid
       in
       trace ("reenter auto -> " ^ outcome_render outcome)
   | 4 ->
       let outcome =
         Compaction_exec.overflow (ensure_t ()) ~session_id:sid
       in
       trace ("reenter overflow -> " ^ outcome_render outcome)
   | _ -> ());
  sync_held ();
  if call.swap = 1 && call.swap_idx >= 0
     && call.swap_idx < List.length !swap_sessions_ref then begin
    let session = List.nth !swap_sessions_ref call.swap_idx in
    Session_store.put !store_ref session;
    gen_counter := Int64.succ !gen_counter;
    Hashtbl.replace gen_table sid !gen_counter
  end
  else if call.swap = 2 then begin
    Session_store.remove !store_ref sid;
    session_order := List.filter (fun id -> id <> sid) !session_order
  end

and scripted_summarize ~session_id ~messages =
  let call = pop_call summarize_script summarize_idx in
  trace
    ("call summarize sid=" ^ session_id ^ " cap="
    ^ opt_int (Hashtbl.find_opt !output_cap_ref session_id)
    ^ " msgs=" ^ msgs_render messages);
  apply_effects session_id call;
  if call.kind = 2 then raise (Failure call.raise_msg);
  if call.kind = 0 then
    Ok { Compaction_exec.text = call.text; usage = call.usage }
  else Error (call.error, call.usage)

and scripted_stream ~session_id ~messages ~on_delta =
  let call = pop_call stream_script stream_idx in
  trace
    ("call stream sid=" ^ session_id ^ " cap="
    ^ opt_int (Hashtbl.find_opt !output_cap_ref session_id)
    ^ " msgs=" ^ msgs_render messages);
  List.iter on_delta call.deltas;
  apply_effects session_id call;
  if call.kind = 2 then raise (Failure call.raise_msg);
  if call.kind = 0 then
    Ok { Compaction_exec.text = call.text; usage = call.usage }
  else Error (call.error, call.usage)

and scripted_native ~session_id ~messages ~keep ~budget =
  let call = pop_call native_script native_idx in
  trace
    ("call native sid=" ^ session_id ^ " keep=" ^ string_of_int keep
    ^ " budget=" ^ string_of_int budget ^ " msgs=" ^ msgs_render messages);
  apply_effects session_id call;
  if call.kind = 2 then raise (Failure call.raise_msg);
  if call.kind = 0 then
    Ok
      { Compaction_exec.native_messages = call.native_messages;
        usage = call.usage }
  else Error (call.error, call.usage)

and classify_error (error : Session_runner.provider_error) =
  if !classify_mode_ref = 1 then
    match List.assoc_opt error.error.type_ !classify_table_ref with
    | Some retryable -> { error with retryable }
    | None -> error
  else if error.retryable then error
  else
    {
      error with
      retryable =
        List.mem error.error.type_
          [ "rate-limit"; "provider.rate-limit"; "internal";
            "provider.internal"; "unknown"; "provider.unknown";
            "incomplete-stream"; "timeout"; "network";
            "provider.transport" ];
    }

and retry_hook ~session_id ~agent ~model ~attempt ~error ~body ~delay_ms =
  let answer =
    match !hook_script with
    | next :: rest ->
        hook_script := rest;
        next
    | [] -> Some delay_ms
  in
  trace
    ("hook sid=" ^ session_id ^ " agent=" ^ agent ^ " model="
    ^ model_render model ^ " attempt=" ^ string_of_int attempt ^ " errtype="
    ^ error.Message.type_ ^ " body=" ^ opt_quote body ^ " delay="
    ^ string_of_int delay_ms ^ " -> " ^ opt_int answer);
  answer

and build_ops () : Compaction_exec.ops =
  {
    Compaction_exec.summarize = scripted_summarize;
    publish;
    persist;
    clear_media;
    settings = !settings_ref;
    model_of =
      (fun sid ->
        match find_session_row sid with Some row -> row.model | None -> None);
    limit_of =
      (fun model ->
        match find_model_row model with
        | Some row -> row.limit
        | None -> { Compaction.context = 0; input = 0; output = 0 });
    jobs = !jobs_ref;
    summarize_stream =
      (if !has_stream_ref then Some scripted_stream else None);
    native_of =
      (fun model ->
        match find_model_row model with Some row -> row.native | None -> false);
    native_compact = scripted_native;
    cache_ttl_of =
      (fun model ->
        match find_model_row model with
        | Some row -> row.cache_ttl
        | None -> None);
    credential_id_of =
      (fun model ->
        match find_model_row model with
        | Some row -> row.credential
        | None -> None);
    idle_compaction = !idle_ref;
    now_ms = Message.now_ms;
    running_background = (fun () -> !background_items_ref);
    system_of =
      (fun sid ->
        match find_session_row sid with Some row -> row.system | None -> []);
    tools_of =
      (fun sid ->
        match find_session_row sid with Some row -> row.tools | None -> []);
    classify_error;
    retry_sleep = (fun ms -> trace ("sleep ms=" ^ string_of_int ms));
    retry_hook;
    output_cap = !output_cap_ref;
  }

let reset () =
  Message.clock := 0L;
  Message.id_counter := 0;
  store_ref := Session_store.create ();
  deep_ref := Session_deep.create ();
  exec_t := None;
  settings_ref := Compaction.default_settings;
  jobs_ref := false;
  idle_ref := false;
  has_stream_ref := false;
  classify_mode_ref := 0;
  classify_table_ref := [];
  model_table_ref := [];
  session_table_ref := [];
  background_items_ref := [];
  bg_sets_ref := [];
  output_cap_ref := Hashtbl.create 8;
  publish_raise_at := -1;
  publish_count := 0;
  persist_raise_at := -1;
  persist_count := 0;
  exn_str := None;
  summarize_script := [];
  stream_script := [];
  native_script := [];
  summarize_idx := 0;
  stream_idx := 0;
  native_idx := 0;
  hook_script := [];
  hook_pushed := 0;
  flatten_pushed := 0;
  jitter_pushed := 0;
  swap_sessions_ref := [];
  session_order := [];
  Hashtbl.clear gen_table;
  gen_counter := 0L;
  held_arena := [];
  active_order := [];
  deep_active_order := [];
  revert_order := [];
  timers_tracked := [];
  caps_order := [];
  nw_tracked := [];
  trace_rev := [];
  Hashtbl.clear Compaction.text_script;
  Hashtbl.clear Compaction.est_script;
  Hashtbl.clear Compaction.native_est_script;
  Hashtbl.clear Compaction.native_window_script;
  Compaction.flatten_script := [];
  Compaction.flatten_trace := (fun s -> trace s);
  Session_runner.jitter_script := []

(* ---- builders ---- *)

let h_tok n = float_of_int n

let h_tokens i o r cr cw : Message.tokens =
  { Message.input = h_tok i; output = h_tok o; reasoning = h_tok r;
    cache_read = h_tok cr; cache_write = h_tok cw }

let h_recorded i o r cr cw cost : Session_usage.recorded =
  { Session_usage.tokens = h_tokens i o r cr cw; cost }

let h_model_ref provider id variant : Message.model_ref =
  { Message.id; providerID = provider; variant }

let h_err type_ message status retry_after : Message.error =
  { Message.type_; message; status; retryAfterMs = retry_after }

let h_perr type_ message status retry_after retryable code body raw
    http_status : Session_runner.provider_error =
  let http =
    if http_status >= 0 then
      Some
        { Provider_error.url = "https://api.example.test/v1";
          status = http_status; headers = [] }
    else None
  in
  Session_runner.provider_error ?code ?raw_message:raw ~retryable ?body ?http
    (h_err type_ message status retry_after)

let h_perr_simple type_ message retryable =
  h_perr type_ message None None retryable None None None (-1)

let h_fpush fb key value = fb := !fb @ [ (key, value) ]

let h_ftext fb key s = h_fpush fb key (Message.String s)

let h_fint fb key n = h_fpush fb key (Message.Int n)

let h_fbool fb key v = h_fpush fb key (Message.Bool v)

let h_ffloat fb key x = h_fpush fb key (Message.Float x)

let h_fobj fb key sub = h_fpush fb key (Message.Object !sub)

let h_farr fb key items = h_fpush fb key (Message.Array !items)

let h_jpush items v = items := !items @ [ v ]

let h_jtext items s = h_jpush items (Message.String s)

let h_jint items n = h_jpush items (Message.Int n)

let h_jobj items fb = h_jpush items (Message.Object !fb)

let h_strs_push v s = v := !v @ [ s ]

let h_repeat s n =
  let buf = Buffer.create (String.length s * n) in
  for _ = 1 to n do Buffer.add_string buf s done;
  Buffer.contents buf

let h_summary_text () =
  "## Objective\nDid the thing.\n## Work State\n### Completed\n- step one\n## Next Move\n1. continue"

let h_sess id =
  let session = Session.make ~id () in
  Session_store.put !store_ref session;
  if not (List.mem id !session_order) then
    session_order := !session_order @ [ id ];
  Hashtbl.replace gen_table id (shell_hash id);
  session

let h_sess_parent (s : Session.t) parent = s.Session.parentID <- Some parent

let h_sess_agent (s : Session.t) agent = s.Session.agent <- Some agent

let h_sess_model (s : Session.t) provider id variant =
  s.Session.model <- Some (h_model_ref provider id variant)

let h_sess_title (s : Session.t) title = s.Session.title <- Some title

let h_sess_loc (s : Session.t) dir ws =
  s.Session.location <- { Session.directory = dir; workspaceID = ws }


let h_sess_replace_loc (s : Session.t) dir ws =
  let s' =
    { s with Session.location = { Session.directory = dir; workspaceID = ws } }
  in
  Session_store.put !store_ref s'

let h_sess_replace_model (s : Session.t) provider id variant =
  let s' = { s with Session.model = Some (h_model_ref provider id variant) } in
  Session_store.put !store_ref s'

let h_sess_times (s : Session.t) upd busy idle arch =
  s.Session.time_updated <- Int64.of_int upd;
  s.Session.time_busy <- Option.map Int64.of_int busy;
  s.Session.time_idle <- Option.map Int64.of_int idle;
  s.Session.time_archived <- Option.map Int64.of_int arch

let h_sess_meta (s : Session.t) fb = s.Session.metadata <- Some !fb

let h_sess_revert (s : Session.t) msg_id =
  s.Session.revert <-
    Some { Session.messageID = msg_id; snapshot = None; files = None };
  Session_deep.stage_revert !deep_ref ~session_id:s.Session.id
    ~message_id:msg_id;
  if not (List.mem s.Session.id !revert_order) then
    revert_order := !revert_order @ [ s.Session.id ]

let empty_model : Message.model_ref =
  { Message.id = ""; providerID = ""; variant = None }

let mk_base id tc : Message.base =
  { Message.id; metadata = None; time_created = Int64.of_int tc }

let mk_msg id kind tc : Message.t =
  let base = mk_base id tc in
  match kind with
  | "user" ->
      Message.User { base; text = ""; files = None; agents = None; skills = None }
  | "assistant" ->
      Message.Assistant
        { base; agent = ""; model = empty_model; credentialID = None;
          content = []; cost = None; tokens = None; error = None }
  | "system" -> Message.System { base; text = ""; description = None }
  | "synthetic" -> Message.Synthetic { base; text = ""; description = None }
  | "agent-selected" ->
      Message.AgentSelected { base; agent = ""; previous = None }
  | "model-selected" ->
      Message.ModelSelected { base; model = empty_model; previous = None }
  | "idle" -> Message.Idle { base; outcome = ""; error = None }
  | "compaction" ->
      Message.Compaction
        { base; reason = "";
          status = Message.Compaction_running { summary = "" } }
  | "location-switched" ->
      Message.LocationSwitched
        { base;
          location = { Message.directory = ""; workspaceID = None };
          projectID = None; subpath = None; previous = None }
  | "skill" -> Message.Skill { base; skill = ""; name = ""; text = "" }
  | "shell" ->
      Message.Shell
        { base; shellID = ""; command = ""; status = ""; exit = None;
          output = None; time_completed = None }
  | _ -> failwith ("bad kind " ^ kind)

let h_msg (s : Session.t) id kind tc =
  let msg = mk_msg id kind tc in
  s.Session.messages_rev <- msg :: s.Session.messages_rev;
  id

let h_mreplace (s : Session.t) msg =
  s.Session.messages_rev <-
    List.map
      (fun m -> if Message.id m = Message.id msg then msg else m)
      s.Session.messages_rev

let h_mfind (s : Session.t) id =
  List.find (fun m -> Message.id m = id) s.Session.messages_rev

let h_mupdate (s : Session.t) id f = h_mreplace s (f (h_mfind s id))

let with_base (m : Message.t) base : Message.t =
  match m with
  | Message.User u -> Message.User { u with base }
  | Message.Assistant a -> Message.Assistant { a with base }
  | Message.System x -> Message.System { x with base }
  | Message.Synthetic x -> Message.Synthetic { x with base }
  | Message.AgentSelected x -> Message.AgentSelected { x with base }
  | Message.ModelSelected x -> Message.ModelSelected { x with base }
  | Message.Idle x -> Message.Idle { x with base }
  | Message.Compaction x -> Message.Compaction { x with base }
  | Message.LocationSwitched x -> Message.LocationSwitched { x with base }
  | Message.Skill x -> Message.Skill { x with base }
  | Message.Shell x -> Message.Shell { x with base }

let h_mtext s id text =
  h_mupdate s id (function
    | Message.User u -> Message.User { u with text }
    | Message.System x -> Message.System { x with text }
    | Message.Synthetic x -> Message.Synthetic { x with text }
    | Message.Skill x -> Message.Skill { x with text }
    | Message.Idle x -> Message.Idle { x with outcome = text }
    | Message.Assistant a ->
        let rest =
          List.filter
            (function Message.Text _ -> false | _ -> true)
            a.content
        in
        let content =
          if text = "" then rest
          else Message.Text { text; native = None } :: rest
        in
        Message.Assistant { a with content }
    | m -> m)

let h_magent s id agent =
  h_mupdate s id (function
    | Message.Assistant a -> Message.Assistant { a with agent }
    | Message.AgentSelected x -> Message.AgentSelected { x with agent }
    | m -> m)

let h_mmodel s id provider mid variant =
  let model = h_model_ref provider mid variant in
  h_mupdate s id (function
    | Message.Assistant a -> Message.Assistant { a with model }
    | Message.ModelSelected x -> Message.ModelSelected { x with model }
    | m -> m)

let h_mtokens s id i o r cr cw =
  h_mupdate s id (function
    | Message.Assistant a ->
        Message.Assistant { a with tokens = Some (h_tokens i o r cr cw) }
    | m -> m)

let h_mcost s id cost =
  h_mupdate s id (function
    | Message.Assistant a -> Message.Assistant { a with cost = Some cost }
    | m -> m)

let h_merror s id type_ message status retry_after =
  let error = Some (h_err type_ message status retry_after) in
  h_mupdate s id (function
    | Message.Assistant a -> Message.Assistant { a with error }
    | Message.Idle x -> Message.Idle { x with error }
    | m -> m)

let h_mmeta s id fb =
  h_mupdate s id (fun m ->
      with_base m { (Message.base_of m) with metadata = Some !fb })

let h_mreason s id reason =
  h_mupdate s id (function
    | Message.Compaction c -> Message.Compaction { c with reason }
    | m -> m)

let h_mdir s id dir =
  h_mupdate s id (function
    | Message.LocationSwitched x ->
        Message.LocationSwitched
          { x with location = { x.location with directory = dir } }
    | m -> m)

let h_mskill s id skill =
  h_mupdate s id (function
    | Message.Skill x -> Message.Skill { x with skill; name = skill }
    | m -> m)

let h_mcommand s id cmd output has =
  h_mupdate s id (function
    | Message.Shell x ->
        Message.Shell
          { x with
            command = cmd;
            output =
              (if has then
                 Some
                   { Message.output; cursor = 0;
                     size = String.length output; truncated = false }
               else None) }
    | m -> m)

let h_mstatus s id status =
  h_mupdate s id (function
    | Message.Compaction c -> Message.Compaction { c with status }
    | m -> m)

let h_mstatus_running s id summary =
  h_mstatus s id (Message.Compaction_running { summary })

let h_mstatus_completed s id provider mid variant cred summary cost tokens
    native =
  h_mstatus s id
    (Message.Compaction_completed
       { model = Some (h_model_ref provider mid variant);
         credentialID = cred; native_messages = native; native_extra = [];
         summary; cost; tokens })

let h_mstatus_completed_nomodel s id summary =
  h_mstatus s id
    (Message.Compaction_completed
       { model = None; credentialID = None; native_messages = None;
         native_extra = []; summary; cost = None; tokens = None })

let h_mstatus_completed_extra s id fb =
  h_mupdate s id (function
    | Message.Compaction c -> (
        match c.status with
        | Message.Compaction_completed comp ->
            Message.Compaction
              { c with
                status =
                  Message.Compaction_completed
                    { comp with native_extra = !fb } }
        | _ -> Message.Compaction c)
    | m -> m)

let h_mstatus_failed s id type_ message status retry_after cost tokens =
  h_mstatus s id
    (Message.Compaction_failed
       { error = h_err type_ message status retry_after; cost; tokens })

let h_model provider id variant ctx input output native ttl cred =
  model_table_ref :=
    !model_table_ref
    @ [ { model = h_model_ref provider id variant;
          limit = { Compaction.context = ctx; input; output };
          native; cache_ttl = ttl; credential = cred } ]

let h_sess_table sid model =
  session_table_ref :=
    !session_table_ref @ [ { sid; model; system = []; tools = [] } ]

let h_sess_table_full sid model system tools =
  session_table_ref :=
    !session_table_ref
    @ [ { sid; model; system = !system; tools = !tools } ]

let empty_provider_error : Session_runner.provider_error =
  Session_runner.provider_error
    { Message.type_ = ""; message = ""; status = None; retryAfterMs = None }

let h_call_ok_x text usage reenter swap swap_idx bg_set =
  { kind = 0; text; usage; error = empty_provider_error; raise_msg = "";
    deltas = []; native_messages = []; reenter; swap; swap_idx; bg_set }

let h_call_err_x error usage reenter swap swap_idx bg_set =
  { kind = 1; text = ""; usage; error; raise_msg = ""; deltas = [];
    native_messages = []; reenter; swap; swap_idx; bg_set }

let h_call_raise_x msg usage =
  { kind = 2; text = ""; usage; error = empty_provider_error;
    raise_msg = msg; deltas = []; native_messages = []; reenter = 0;
    swap = 0; swap_idx = -1; bg_set = -1 }

let h_sum_push c = summarize_script := !summarize_script @ [ c ]

let h_stream_push c = stream_script := !stream_script @ [ c ]

let h_native_push c = native_script := !native_script @ [ c ]

let h_sum_ok text usage = h_sum_push (h_call_ok_x text usage 0 0 (-1) (-1))

let h_sum_ok_x text usage reenter swap swap_idx bg_set =
  h_sum_push (h_call_ok_x text usage reenter swap swap_idx bg_set)

let h_sum_err error usage =
  h_sum_push (h_call_err_x error usage 0 0 (-1) (-1))

let h_sum_err_x error usage reenter swap swap_idx bg_set =
  h_sum_push (h_call_err_x error usage reenter swap swap_idx bg_set)

let h_sum_raise msg usage = h_sum_push (h_call_raise_x msg usage)

let h_stream_ok text usage deltas =
  h_stream_push { (h_call_ok_x text usage 0 0 (-1) (-1)) with deltas = !deltas }

let h_stream_ok_x text usage deltas reenter swap swap_idx bg_set =
  h_stream_push
    { (h_call_ok_x text usage reenter swap swap_idx bg_set) with
      deltas = !deltas }

let h_stream_err error usage =
  h_stream_push (h_call_err_x error usage 0 0 (-1) (-1))

let h_stream_err_x error usage reenter swap swap_idx bg_set =
  h_stream_push (h_call_err_x error usage reenter swap swap_idx bg_set)

let h_stream_raise msg usage = h_stream_push (h_call_raise_x msg usage)

let h_native_ok msgs usage =
  h_native_push
    { (h_call_ok_x "" usage 0 0 (-1) (-1)) with native_messages = !msgs }

let h_native_ok_x msgs usage reenter swap swap_idx bg_set =
  h_native_push
    { (h_call_ok_x "" usage reenter swap swap_idx bg_set) with
      native_messages = !msgs }

let h_native_err error usage =
  h_native_push (h_call_err_x error usage 0 0 (-1) (-1))

let h_native_err_x error usage reenter swap swap_idx bg_set =
  h_native_push (h_call_err_x error usage reenter swap swap_idx bg_set)

let h_native_raise msg usage = h_native_push (h_call_raise_x msg usage)

let h_flatten v =
  Compaction.flatten_script := !Compaction.flatten_script @ [ v ];
  incr flatten_pushed

let h_hook v =
  hook_script := !hook_script @ [ v ];
  incr hook_pushed

let h_jitter x =
  Session_runner.jitter_script := !Session_runner.jitter_script @ [ x ];
  incr jitter_pushed

let h_est id plain anchored =
  Hashtbl.replace Compaction.est_script id (plain, anchored)

let h_native_est id plain _anchored =
  Hashtbl.replace Compaction.native_est_script id plain

let h_text_script id text =
  Hashtbl.replace Compaction.text_script id text

let h_classify type_ retryable =
  classify_table_ref := !classify_table_ref @ [ (type_, retryable) ]

let h_native_window checkpoint_id =
  let msgs = ref [] in
  nw_tracked := !nw_tracked @ [ (checkpoint_id, msgs) ];
  Hashtbl.replace Compaction.native_window_script checkpoint_id [];
  checkpoint_id

let nw_msgs cid =
  List.assoc cid !nw_tracked

let h_nw_msg cid id kind tc =
  let msgs = nw_msgs cid in
  msgs := !msgs @ [ mk_msg id kind tc ];
  Hashtbl.replace Compaction.native_window_script cid !msgs;
  id

let h_nw_update cid id f =
  let msgs = nw_msgs cid in
  msgs :=
    List.map (fun m -> if Message.id m = id then f m else m) !msgs;
  Hashtbl.replace Compaction.native_window_script cid !msgs

let h_nw_text cid id text =
  h_nw_update cid id (function
    | Message.User u -> Message.User { u with text }
    | Message.System x -> Message.System { x with text }
    | Message.Synthetic x -> Message.Synthetic { x with text }
    | Message.Skill x -> Message.Skill { x with text }
    | Message.Assistant a ->
        Message.Assistant
          { a with
            content =
              (if text = "" then []
               else [ Message.Text { text; native = None } ]) }
    | m -> m)

let h_nw_meta cid id fb =
  h_nw_update cid id (fun m ->
      with_base m { (Message.base_of m) with metadata = Some !fb })

let h_nw_status_completed cid id summary =
  h_nw_update cid id (function
    | Message.Compaction c ->
        Message.Compaction
          { c with
            status =
              Message.Compaction_completed
                { model = None; credentialID = None;
                  native_messages = None; native_extra = []; summary;
                  cost = None; tokens = None } }
    | m -> m)

let h_swap_sess id =
  let session = Session.make ~id () in
  swap_sessions_ref := !swap_sessions_ref @ [ session ];
  session

let h_swap_model (s : Session.t) provider id variant =
  s.Session.model <- Some (h_model_ref provider id variant)

let h_bg fb = background_items_ref := !background_items_ref @ [ Message.Object !fb ]

let h_bg_raw v = background_items_ref := !background_items_ref @ [ v ]

let h_bg_set_new () =
  bg_sets_ref := !bg_sets_ref @ [ [] ];
  List.length !bg_sets_ref - 1

let h_bg_set_push idx fb =
  bg_sets_ref :=
    List.mapi
      (fun i items -> if i = idx then items @ [ Message.Object !fb ] else items)
      !bg_sets_ref

let h_settings auto keep background =
  settings_ref := { !settings_ref with auto; keep; background };
  rebuild_t ()

let h_settings_buffer_pct x =
  settings_ref := { !settings_ref with buffer = Some (Compaction.Percent x) };
  rebuild_t ()

let h_settings_buffer_tokens n =
  settings_ref := { !settings_ref with buffer = Some (Compaction.Tokens n) };
  rebuild_t ()

let h_now t = Message.clock := Int64.of_int t

let h_jobs v =
  jobs_ref := v;
  rebuild_t ()

let h_idle_flag v =
  idle_ref := v;
  rebuild_t ()

let h_has_stream v =
  has_stream_ref := v;
  rebuild_t ()

let h_classify_mode v = classify_mode_ref := v

let h_publish_raise at = publish_raise_at := at

let h_persist_raise at = persist_raise_at := at

let h_inbox sid id kind delivery after =
  ignore
    (Session_deep.admit_locked !deep_ref ~time_created:(Message.now_ms ())
       ~session_id:sid ~id ~kind ~payload:(Message.Object []) ~delivery
       ~admitted_after:after)

let h_active sid pending =
  let t = ensure_t () in
  Hashtbl.replace t.active sid (ref pending);
  if not (List.mem sid !active_order) then
    active_order := !active_order @ [ sid ]

let h_deep_active sid =
  Session_deep.mark_active !deep_ref sid true;
  if not (List.mem sid !deep_active_order) then
    deep_active_order := !deep_active_order @ [ sid ]

let h_cap sid cap = Hashtbl.replace !output_cap_ref sid cap

let h_held_new sid keep_id fingerprint tail_limit first_id =
  let held : Compaction_exec.precomputed =
    { Compaction_exec.idle = ref None; first_id; keep_id; fingerprint;
      tail_limit; failures = 0; usage = ref []; result = ref None;
      cancelled = ref false; thread = ref None }
  in
  let t = ensure_t () in
  Hashtbl.replace t.precomputed sid held;
  held_arena := !held_arena @ [ (sid, held) ];
  held

let h_held_ok (held : Compaction_exec.precomputed) summary fb =
  held.result :=
    Some (Ok { Compaction_exec.summary; metadata = !fb })

let h_held_err (held : Compaction_exec.precomputed) type_ message =
  held.result := Some (Error (h_err type_ message None None))

let h_held_idle (held : Compaction_exec.precomputed) id start expires =
  held.idle :=
    Some
      { Compaction_exec.id; start = Int64.of_int start;
        expires = Int64.of_int expires }

let h_held_usage (held : Compaction_exec.precomputed) r =
  held.usage := !(held.usage) @ [ r ]

let h_held_failures (held : Compaction_exec.precomputed) n =
  let _ = n in
  ()

let h_held_cancelled (held : Compaction_exec.precomputed) v =
  held.cancelled := v

let h_entries (s : Session.t) =
  Compaction.window_entries (Session.history s)

let h_fingerprint s = Compaction_exec.entries_fingerprint (h_entries s)

let h_fingerprint_prefix s n =
  let entries = h_entries s in
  Compaction_exec.entries_fingerprint
    (List.filteri (fun i _ -> i < n) entries)

let h_base_session sid =
  let s = h_sess sid in
  h_model "prov" "m1" None 10000 0 1000 false None (Some "cred1");
  h_sess_table sid (Some (h_model_ref "prov" "m1" None));
  h_settings true 15 true;
  h_now 100000;
  let u1 = h_msg s "u1" "user" 1000 in
  h_mtext s u1 ("u1 " ^ h_repeat "a" 37);
  let a1 = h_msg s "a1" "assistant" 2000 in
  h_mtext s a1 "ok";
  h_magent s a1 "build";
  h_mmodel s a1 "prov" "m1" None;
  h_mtokens s a1 9000 100 0 0 0;
  let u2 = h_msg s "u2" "user" 3000 in
  h_mtext s u2 ("u2 " ^ h_repeat "b" 37);
  let u3 = h_msg s "u3" "user" 4000 in
  h_mtext s u3 ("u3 " ^ h_repeat "c" 37);
  let u4 = h_msg s "u4" "user" 5000 in
  h_mtext s u4 ("u4 " ^ h_repeat "d" 37);
  h_est "u1" 100 100;
  h_est "a1" 100 100;
  h_est "u2" 100 100;
  h_est "u3" 100 100;
  h_est "u4" 100 100;
  s

(* ---- entry wrappers ---- *)

let record_exn exn = exn_str := Some (Printexc.to_string exn)

let h_execute sid reason input_id held collect force =
  let t = ensure_t () in
  let lists =
    if collect then
      Some (fun () -> Compaction_exec.collect_lists t sid ())
    else None
  in
  let outcome =
    try
      Compaction_exec.execute t.ops !store_ref ~session_id:sid ~reason
        ~input_id ?held ?lists ~force ()
    with exn ->
      record_exn exn;
      Compaction_exec.Skipped
  in
  sync_held ();
  outcome

let h_wake sid promotable =
  (try
     Compaction_exec.wake (ensure_t ()) ~session_id:sid ~promotable ()
   with exn -> record_exn exn);
  sync_held ()

let h_compact sid id delivery =
  let admission =
    Session_deep.admit_compaction !deep_ref !store_ref ~session_id:sid ?id
      ~delivery ()
  in
  (match admission with
   | Session_deep.Compaction_admitted _ ->
       h_wake sid Session_runner.Promotable_input
   | _ -> ());
  admission

let h_run_trigger sid reason =
  let outcome =
    try
      Compaction_exec.run_trigger (ensure_t ()) ~session_id:sid ~reason
    with exn ->
      record_exn exn;
      Compaction_exec.Skipped
  in
  sync_held ();
  outcome

let h_auto sid = h_run_trigger sid "auto"

let h_overflow sid = h_run_trigger sid "overflow"

let wait_held sid =
  let t = ensure_t () in
  let rec poll n =
    match Hashtbl.find_opt t.precomputed sid with
    | Some held when !(held.result) <> None ->
        (match !(held.thread) with
         | Some th -> Thread.join th
         | None -> ())
    | Some held when !(held.cancelled) && n <= 0 ->
        (match !(held.thread) with
         | Some th -> Thread.join th
         | None -> ())
    | _ ->
        if n > 0 then begin
          Thread.delay 0.005;
          poll (n - 1)
        end
  in
  poll 400;
  sync_held ()

let h_precompute sid estimate_total idle =
  let t = ensure_t () in
  let window_pred =
    match (idle, Session_store.get !store_ref sid) with
    | Some (started, ttl), Some sess ->
        Compaction_exec.idle_window_of t sess
          (Compaction.window_entries (Session.history sess))
          ~started:(Int64.of_int started) ~ttl
    | _ -> None
  in
  let idle_arg =
    Option.map (fun (started, ttl) -> (Int64.of_int started, ttl)) idle
  in
  (try
     Compaction_exec.precompute t ~session_id:sid ?estimate_total
       ?idle:idle_arg ()
   with exn -> record_exn exn);
  sync_held ();
  match window_pred with
  | Some w -> (
      match Hashtbl.find_opt t.timers sid with
      | Some cancelled ->
          let sess = Session_store.get !store_ref sid in
          timers_tracked :=
            !timers_tracked
            @ [ { tsid = sid; twindow = w;
                  tmodel =
                    (match sess with
                     | Some s -> s.Session.model
                     | None -> None);
                  tloc_dir =
                    (match sess with
                     | Some s -> s.Session.location.directory
                     | None -> "");
                  tloc_ws =
                    (match sess with
                     | Some s -> s.Session.location.workspaceID
                     | None -> None);
                  tcancelled = cancelled; tfired = ref false;
                  tarm_now = Message.now_ms (); tarm_real = Unix.gettimeofday () } ]
      | None -> ())
  | None -> ()

let h_wait_timer sid =
  let track =
    List.find_opt (fun tr -> tr.tsid = sid && not !(tr.tfired)) !timers_tracked
  in
  match track with
  | None -> ()
  | Some tr ->
      let delay_s =
        Int64.to_float (Int64.sub tr.twindow.start tr.tarm_now) /. 1000.
      in
      let deadline = tr.tarm_real +. max delay_s 0. +. 0.35 in
      let rec poll () =
        sync_held ();
        let fired_held =
          List.exists
            (fun (hsid, (held : Compaction_exec.precomputed)) ->
              hsid = sid
              && (match !(held.idle) with
                  | Some w -> w.id = tr.twindow.id
                  | None -> false))
            !held_arena
        in
        if fired_held then begin
          tr.tfired := true;
          wait_held sid
        end
        else if Unix.gettimeofday () >= deadline then tr.tfired := true
        else begin
          Thread.delay 0.005;
          poll ()
        end
      in
      poll ()

let h_resume sid =
  let result =
    try Compaction_exec.resume (ensure_t ()) ~session_id:sid
    with exn ->
      record_exn exn;
      false
  in
  sync_held ();
  result

let h_cancel_timer sid =
  Compaction_exec.cancel_timer (ensure_t ()) sid

let h_take_held sid =
  let held = Compaction_exec.take_held (ensure_t ()) sid in
  sync_held ();
  held

(* ---- dump ---- *)

let print_line s =
  print_endline s;
  flush stdout

let h_dump_trace () = List.iter print_line (List.rev !trace_rev)

let agent_of = function
  | Message.Assistant a -> a.agent
  | Message.AgentSelected a -> a.agent
  | _ -> ""

let model_of = function
  | Message.Assistant a -> a.model
  | Message.ModelSelected m -> m.model
  | _ -> empty_model

let tokens_of = function
  | Message.Assistant a -> a.tokens
  | _ -> None

let error_of = function
  | Message.Assistant a -> a.error
  | Message.Idle i -> i.error
  | _ -> None

let cost_of = function
  | Message.Assistant a -> a.cost
  | _ -> None

let reason_of = function
  | Message.Compaction c -> c.reason
  | _ -> ""

let dir_of = function
  | Message.LocationSwitched l -> l.location.directory
  | _ -> ""

let skill_of = function
  | Message.Skill s -> s.name
  | _ -> ""

let cmd_of = function
  | Message.Shell s -> s.command
  | _ -> ""

let shellout_of = function
  | Message.Shell s -> (
      match s.output with Some o -> quote o.output | None -> "-")
  | _ -> "-"

let session_line (s : Session.t) =
  "session " ^ s.Session.id ^ " parent=" ^ opt_str s.Session.parentID
  ^ " agent=" ^ opt_str s.Session.agent ^ " model="
  ^ opt_model_render s.Session.model ^ " title=" ^ opt_quote s.Session.title
  ^ " loc=" ^ quote s.Session.location.directory ^ "/"
  ^ opt_quote s.Session.location.workspaceID ^ " upd="
  ^ Int64.to_string s.Session.time_updated ^ " busy="
  ^ opt_int64 s.Session.time_busy ^ " idle=" ^ opt_int64 s.Session.time_idle
  ^ " arch=" ^ opt_int64 s.Session.time_archived ^ " gen="
  ^ Int64.to_string
      (Option.value (Hashtbl.find_opt gen_table s.Session.id) ~default:0L)
  ^ " revert="
  ^ opt_str
      (Option.map (fun (r : Session.revert) -> r.messageID) s.Session.revert)
  ^ " meta=" ^ opt_fields_render s.Session.metadata

let msg_line m =
  let base = Message.base_of m in
  "msg " ^ msg_render m ^ " tc=" ^ Int64.to_string base.time_created ^ " meta="
  ^ opt_fields_render base.metadata ^ " agent=" ^ quote (agent_of m)
  ^ " model=" ^ model_render (model_of m) ^ " tokens="
  ^ opt_tokens_render (tokens_of m) ^ " err=" ^ opt_error_render (error_of m)
  ^ " cost=" ^ opt_bits (cost_of m) ^ " reason=" ^ quote (reason_of m)
  ^ " dir=" ^ quote (dir_of m) ^ " skill=" ^ quote (skill_of m) ^ " cmd="
  ^ quote (cmd_of m) ^ " shellout=" ^ shellout_of m

let h_dump_sessions () =
  List.iter
    (fun sid ->
      match Session_store.get !store_ref sid with
      | Some s ->
          print_line (session_line s);
          List.iter (fun m -> print_line (msg_line m)) (Session.history s)
      | None -> ())
    !session_order

let h_dump_inbox () =
  List.iter
    (fun (item : Session_deep.inbox_item) ->
      print_line
        ("inbox " ^ item.id ^ " sid=" ^ item.session_id ^ " kind=" ^ item.kind
        ^ " del=" ^ item.delivery ^ " tc=" ^ Int64.to_string item.time_created
        ^ " after=" ^ string_of_int item.admitted_after ^ " seq="
        ^ string_of_int item.enqueued_seq ^ " wake="
        ^ bool_str item.wake_on_restart))
    !(!deep_ref.inbox)

let h_dump_active () =
  let t = ensure_t () in
  List.iter
    (fun sid ->
      match Hashtbl.find_opt t.active sid with
      | Some pending ->
          print_line ("active " ^ sid ^ " pending=" ^ pending_render !pending)
      | None -> ())
    !active_order

let held_done (held : Compaction_exec.precomputed) =
  match !(held.thread) with
  | None -> true
  | Some _ -> !(held.result) <> None || !(held.cancelled)

let h_dump_held () =
  sync_held ();
  let t = ensure_t () in
  List.iteri
    (fun i (sid, (held : Compaction_exec.precomputed)) ->
      match Hashtbl.find_opt t.precomputed sid with
      | Some current when current == held ->
          print_line ("precomp " ^ sid ^ " held=" ^ string_of_int i)
      | _ -> ())
    !held_arena;
  List.iteri
    (fun i (_sid, (held : Compaction_exec.precomputed)) ->
      print_line
        ("held " ^ string_of_int i ^ " idle=" ^ opt_window_render !(held.idle)
        ^ " first=" ^ opt_str held.first_id ^ " keep=" ^ quote held.keep_id
        ^ " fp=" ^ held.fingerprint ^ " tail=" ^ string_of_int held.tail_limit
        ^ " failures=" ^ string_of_int held.failures ^ " usage=["
        ^ String.concat "," (List.map recorded_render !(held.usage))
        ^ "] result=" ^ held_result_render !(held.result) ^ " cancelled="
        ^ bool_str !(held.cancelled) ^ " done=" ^ bool_str (held_done held)))
    !held_arena

let h_dump_timers_caps () =
  List.iter
    (fun tr ->
      print_line
        ("timer " ^ tr.tsid ^ " cancelled=" ^ bool_str !(tr.tcancelled)
        ^ " fired=" ^ bool_str !(tr.tfired) ^ " win="
        ^ window_render tr.twindow ^ " model=" ^ opt_model_render tr.tmodel
        ^ " loc=" ^ quote tr.tloc_dir ^ "/" ^ opt_quote tr.tloc_ws))
    !timers_tracked;
  Hashtbl.iter
    (fun sid _ ->
      if not (List.mem sid !caps_order) then
        caps_order := !caps_order @ [ sid ])
    !output_cap_ref;
  List.iter
    (fun sid ->
      match Hashtbl.find_opt !output_cap_ref sid with
      | Some cap -> print_line ("cap " ^ sid ^ " cap=" ^ string_of_int cap)
      | None -> ())
    !caps_order

let h_dump_misc () =
  List.iter
    (fun sid ->
      if Session_deep.is_active !deep_ref sid then
        print_line ("deepactive " ^ sid))
    !deep_active_order;
  List.iter
    (fun sid ->
      if
        (not (List.mem sid !deep_active_order))
        && Session_deep.is_active !deep_ref sid
      then print_line ("deepactive " ^ sid))
    !session_order;
  List.iter
    (fun sid ->
      let msg =
        match Hashtbl.find_opt !deep_ref.reverts sid with
        | Some r -> Some r.Session_deep.message_id
        | None -> (
            match Session_store.get !store_ref sid with
            | Some s ->
                Option.map
                  (fun (r : Session.revert) -> r.messageID)
                  s.Session.revert
            | None -> None)
      in
      match msg with
      | Some m -> print_line ("revert " ^ sid ^ " msg=" ^ m)
      | None -> ())
    !revert_order;
  print_line ("exn " ^ opt_quote !exn_str);
  print_line
    ("now=" ^ Int64.to_string (Message.now_ms ()) ^ " idcounter="
    ^ string_of_int !Message.id_counter ^ " sumidx="
    ^ string_of_int !summarize_idx ^ " streamidx=" ^ string_of_int !stream_idx
    ^ " nativeidx=" ^ string_of_int !native_idx ^ " flatidx="
    ^ string_of_int
        (!flatten_pushed - List.length !Compaction.flatten_script)
    ^ " hookidx="
    ^ string_of_int (!hook_pushed - List.length !hook_script)
    ^ " jitidx="
    ^ string_of_int
        (!jitter_pushed - List.length !Session_runner.jitter_script))

let h_dump () =
  h_dump_trace ();
  print_line "-- state";
  h_dump_sessions ();
  h_dump_inbox ();
  h_dump_active ();
  h_dump_held ();
  h_dump_timers_caps ();
  h_dump_misc ()

let h_begin name =
  reset ();
  print_line ("== " ^ name)

let h_sub name = print_line ("-- sub " ^ name)

let h_outcome o = print_line ("-- outcome " ^ outcome_render o)

let h_admission = function
  | Session_deep.Compaction_admitted item ->
      print_line
        ("-- admission Admitted item=" ^ item.id ^ " sid=" ^ item.session_id
        ^ " kind=" ^ item.kind ^ " del=" ^ item.delivery ^ " after="
        ^ string_of_int item.admitted_after)
  | Session_deep.Compaction_conflict id ->
      print_line ("-- admission Conflict " ^ id)
  | Session_deep.Compaction_session_not_found ->
      print_line "-- admission NotFound"

let h_bool_out name v = print_line ("-- " ^ name ^ " " ^ bool_str v)

let h_i64_out name v = print_line ("-- " ^ name ^ " " ^ string_of_int v)

let h_opt_i64_out name v = print_line ("-- " ^ name ^ " " ^ opt_int v)

let h_str_out name v = print_line ("-- " ^ name ^ " " ^ quote v)

let h_raw_out name v = print_line ("-- " ^ name ^ " " ^ v)

let h_fields_out name fb = print_line ("-- " ^ name ^ " " ^ fields_render !fb)

let h_jsons_out name items =
  print_line
    ("-- " ^ name ^ " ["
    ^ String.concat "," (List.map json_render items)
    ^ "]")

let h_plan_out name = function
  | Compaction.Skipped ->
      print_line
        ("-- " ^ name
       ^ " skipped=true budget=0 has=false keep=- kept=\"\" update=false prompt=\"\"")
  | Compaction.Proceed p ->
      print_line
        ("-- " ^ name ^ " skipped=false budget=" ^ string_of_int p.budget
        ^ " " ^ split_render p.split ^ " update=" ^ bool_str p.update
        ^ " prompt=" ^ quote p.prompt)

let h_plan_items_out name items =
  print_line
    ("-- " ^ name ^ " ["
    ^ String.concat ","
        (List.map
           (fun (item : Session_runner.plan_item) ->
             item.plan_id ^ "/" ^ inbox_kind_render item.kind ^ "/"
             ^ delivery_render item.delivery)
           items)
    ^ "]")

(* ---- scenarios ---- *)

let sc_01a_helpers_pure () =
  h_begin "helpers_pure";
  let base = ref [] in
  h_fint base "a" 1;
  h_ftext base "b" "x";
  let overlay = ref [] in
  h_ftext overlay "b" "y";
  h_fbool overlay "c" true;
  let merge1 = ref (Compaction_exec.merge_metadata !base !overlay) in
  h_fields_out "merge1" merge1;
  let empty = ref [] in
  let merge2 = ref (Compaction_exec.merge_metadata !empty !overlay) in
  h_fields_out "merge2" merge2;
  let merge3 = ref (Compaction_exec.merge_metadata !base !empty) in
  h_fields_out "merge3" merge3;
  let dup = ref [] in
  h_fint dup "a" 1;
  h_fint dup "a" 2;
  let dupo = ref [] in
  h_fint dupo "a" 3;
  let merge4 = ref (Compaction_exec.merge_metadata !dup !dupo) in
  h_fields_out "merge4" merge4;
  h_bool_out "filled empty" (Compaction.summary_filled "");
  h_bool_out "filled hello" (Compaction.summary_filled "hello");
  h_bool_out "filled goal" (Compaction.summary_filled "## Objective\nx");
  h_bool_out "filled goalsp" (Compaction.summary_filled "  ## Objective  \ny");
  h_bool_out "filled nope" (Compaction.summary_filled "## Goal");
  h_bool_out "filled done" (Compaction.summary_filled "### Completed");
  h_bool_out "filled prog"
    (Compaction.summary_filled "## Work State\n### Active");
  h_bool_out "filled mid"
    (Compaction.summary_filled "text\n## Next Move\nmore");
  h_i64_out "ttl none" (Compaction.cache_lifetime None);
  h_i64_out "ttl 5m" (Compaction.cache_lifetime (Some "5m"));
  h_i64_out "ttl 30m" (Compaction.cache_lifetime (Some "30m"));
  h_i64_out "ttl 1h" (Compaction.cache_lifetime (Some "1h"));
  h_i64_out "ttl 0m" (Compaction.cache_lifetime (Some "0m"));
  h_i64_out "ttl 90s" (Compaction.cache_lifetime (Some "90s"));
  h_i64_out "ttl 2d" (Compaction.cache_lifetime (Some "2d"));
  h_i64_out "ttl 500ms" (Compaction.cache_lifetime (Some "500ms"));
  h_i64_out "ttl x" (Compaction.cache_lifetime (Some "x"));
  h_i64_out "ttl 5x" (Compaction.cache_lifetime (Some "5x"));
  h_i64_out "ttl m" (Compaction.cache_lifetime (Some "m"));
  h_i64_out "ttl 5" (Compaction.cache_lifetime (Some "5"));
  h_i64_out "ttl 10m30s" (Compaction.cache_lifetime (Some "10m30s"));
  let l1 : Compaction.limit = { context = 100000; input = 0; output = 0 } in
  let l2 : Compaction.limit = { context = 100000; input = 80000; output = 5000 } in
  let l3 : Compaction.limit = { context = 1000; input = 0; output = 100 } in
  let e1 : Compaction.estimate = { measured = 90000; estimated = 5000 } in
  let e2 : Compaction.estimate = { measured = 0; estimated = 200000 } in
  h_i64_out "ol l1 none" (Compaction.output_limit l1);
  h_i64_out "ol l1 e1" (Compaction.output_limit ~input_tokens:e1 l1);
  h_i64_out "ol l2 e1" (Compaction.output_limit ~input_tokens:e1 l2);
  h_i64_out "ol l2 e2" (Compaction.output_limit ~input_tokens:e2 l2);
  h_i64_out "ol l3 none" (Compaction.output_limit l3);
  h_i64_out "fit l1 none" (Compaction.fit_output ~current:20000 l1 None);
  h_i64_out "fit l1 e1" (Compaction.fit_output ~current:20000 l1 (Some e1));
  h_i64_out "fit l2 e2" (Compaction.fit_output ~current:20000 l2 (Some e2));
  h_i64_out "fit l3 e1" (Compaction.fit_output ~current:20000 l3 (Some e1));
  h_i64_out "fit l1 small" (Compaction.fit_output ~current:100 l1 (Some e1));
  h_i64_out "est empty" (Compaction.estimate_text "");
  h_i64_out "est abcd" (Compaction.estimate_text "abcd");
  h_i64_out "est abcde" (Compaction.estimate_text "abcde");
  h_i64_out "est euro" (Compaction.estimate_text "\xe2\x82\xac");
  let emoji = "\xf0\x9f\x98\x80" in
  h_i64_out "est emoji" (Compaction.estimate_text emoji);
  h_i64_out "est inv" (Compaction.estimate_text "\xff\xff\xff");
  h_i64_out "est aeurob" (Compaction.estimate_text "a\xe2\x82\xacb");
  h_str_out "trunc hw5" (Compaction.truncate_text "hello world" 5);
  h_str_out "trunc h10" (Compaction.truncate_text "hello" 10);
  h_str_out "trunc euro2"
    (Compaction.truncate_text "\xe2\x82\xac\xe2\x82\xac\xe2\x82\xac\xe2\x82\xac" 2);
  h_str_out "trunc zero" (Compaction.truncate_text "abcdef" 0);
  h_str_out "trunc neg" (Compaction.truncate_text "abcdef" (-1));
  h_str_out "trunc emoji1" (Compaction.truncate_text (emoji ^ emoji ^ emoji) 1);
  h_str_out "clean1" (Compaction.clean_text "  a  b  ");
  h_str_out "clean2" (Compaction.clean_text "a\n\nb");
  h_str_out "clean3" (Compaction.clean_text "\t x \r\n y ");
  h_str_out "clean4" (Compaction.clean_text "");
  h_opt_i64_out "shrink 0 1000"
    (Compaction.next_shrink_target ~rejections:0 ~rejected:1000);
  h_opt_i64_out "shrink 1 1000"
    (Compaction.next_shrink_target ~rejections:1 ~rejected:1000);
  h_opt_i64_out "shrink 2 1000"
    (Compaction.next_shrink_target ~rejections:2 ~rejected:1000);
  h_opt_i64_out "shrink 3 1000"
    (Compaction.next_shrink_target ~rejections:3 ~rejected:1000);
  h_opt_i64_out "shrink 4 1000"
    (Compaction.next_shrink_target ~rejections:4 ~rejected:1000);
  h_opt_i64_out "shrink 0 0"
    (Compaction.next_shrink_target ~rejections:0 ~rejected:0);
  h_opt_i64_out "shrink 2 7"
    (Compaction.next_shrink_target ~rejections:2 ~rejected:7);
  h_opt_i64_out "shrink 1 3"
    (Compaction.next_shrink_target ~rejections:1 ~rejected:3);
  h_str_out "prompt fff" (Compaction.build_prompt ~update:false ());
  h_str_out "prompt tff" (Compaction.build_prompt ~update:true ());
  h_str_out "prompt ftf" (Compaction.build_prompt ~legacy:true ~update:false ());
  h_str_out "prompt ttf" (Compaction.build_prompt ~legacy:true ~update:true ());
  h_str_out "prompt fft" (Compaction.build_prompt ~jobs:true ~update:false ());
  h_str_out "prompt tft" (Compaction.build_prompt ~jobs:true ~update:true ());
  h_dump ()

let sc_01b_plan_fp_held () =
  h_begin "plan_fp_held";
  let s = h_base_session "ses_p" in
  let entries = h_entries s in
  let settings : Compaction.settings =
    { auto = true; buffer = None; keep = 15; background = true }
  in
  let limit : Compaction.limit = { context = 10000; input = 0; output = 1000 } in
  let model = h_model_ref "prov" "m1" None in
  let est_small : Compaction.estimate = { measured = 0; estimated = 100 } in
  let est_due : Compaction.estimate = { measured = 9000; estimated = 300 } in
  h_plan_out "plan auto notdue"
    (Compaction.plan ~settings ~limit ~model
       ~reason:Compaction.Auto_trigger ~estimate:est_small entries);
  h_plan_out "plan auto due"
    (Compaction.plan ~settings ~limit ~model
       ~reason:Compaction.Auto_trigger ~estimate:est_due entries);
  h_plan_out "plan manual"
    (Compaction.plan ~settings ~limit ~model
       ~reason:Compaction.Manual_trigger ~estimate:est_small entries);
  h_plan_out "plan overflow"
    (Compaction.plan ~settings ~limit ~model
       ~reason:Compaction.Overflow_trigger ~estimate:est_due entries);
  let settings_noauto : Compaction.settings =
    { auto = false; buffer = None; keep = 15; background = true }
  in
  h_plan_out "plan noauto"
    (Compaction.plan ~settings:settings_noauto ~limit ~model
       ~reason:Compaction.Auto_trigger ~estimate:est_due entries);
  let settings_tok : Compaction.settings =
    { auto = true; buffer = Some (Compaction.Tokens 500); keep = 15;
      background = true }
  in
  h_plan_out "plan buftok"
    (Compaction.plan ~settings:settings_tok ~limit ~model
       ~reason:Compaction.Auto_trigger ~estimate:est_due entries);
  let settings_pct : Compaction.settings =
    { auto = true; buffer = Some (Compaction.Percent 50.0); keep = 15;
      background = true }
  in
  h_plan_out "plan bufpct"
    (Compaction.plan ~settings:settings_pct ~limit ~model
       ~reason:Compaction.Auto_trigger ~estimate:est_due entries);
  h_plan_out "plan jobs"
    (Compaction.plan ~jobs:true ~settings ~limit ~model
       ~reason:Compaction.Auto_trigger ~estimate:est_due entries);
  let fp = h_fingerprint_prefix s 4 in
  h_raw_out "fp" fp;
  let held = h_held_new "ses_p" "u4" fp 100000 (Some "u1") in
  h_i64_out "heldidx valid" (Compaction_exec.held_index held entries);
  let held2 = h_held_new "ses_p" "nope" fp 100000 (Some "u1") in
  h_i64_out "heldidx nokeep" (Compaction_exec.held_index held2 entries);
  let held3 = h_held_new "ses_p" "u4" "badfp" 100000 (Some "u1") in
  h_i64_out "heldidx badfp" (Compaction_exec.held_index held3 entries);
  let u5 = h_msg s "u5" "user" 6000 in
  h_mtext s u5 ("u5 " ^ h_repeat "e" 37);
  h_est "u5" 100 100;
  let entries2 = h_entries s in
  h_i64_out "heldidx tail" (Compaction_exec.held_index held entries2);
  h_raw_out "fp2" (h_fingerprint s);
  let held4 = h_held_new "ses_p" "u4" fp 100000 (Some "zzz") in
  h_i64_out "heldidx badfirst" (Compaction_exec.held_index held4 entries2);
  h_dump ()

let h_retry_out name r (state : Session_runner.retry_state) attempt =
  print_line
    ("-- retry " ^ name ^ " -> " ^ opt_int r ^ " attempt="
    ^ string_of_int !attempt ^ " general=" ^ string_of_int state.general
    ^ " timeouts=" ^ string_of_int state.timeouts ^ " unreach="
    ^ string_of_int state.unreachable_count ^ " waited="
    ^ string_of_int state.unreachable_waited_ms)

let h_classify_out name (e : Session_runner.provider_error) =
  print_line
    ("-- classify " ^ name ^ " -> " ^ e.error.type_ ^ "/"
    ^ bool_str e.retryable)

let sc_01c_retry_classify () =
  h_begin "retry_classify";
  let model = h_model_ref "prov" "m1" None in
  let ops = (ensure_t ()).ops in
  let state = Session_runner.fresh_retry_state () in
  let attempt = ref 1 in
  h_hook (Some 5000);
  let r1 =
    Compaction_exec.retry_with_hook ops ~session_id:"ses_r" ~agent:"build"
      ~model ~retry_state:state ~retry_attempt:attempt
      (h_perr "rate-limit" "slow" (Some 429) (Some 7000) true None None None (-1))
  in
  h_retry_out "a override" r1 state attempt;
  h_jitter 0.5;
  h_hook (Some (-1));
  let r2 =
    Compaction_exec.retry_with_hook ops ~session_id:"ses_r" ~agent:"build"
      ~model ~retry_state:state ~retry_attempt:attempt
      (h_perr "rate-limit" "slow" (Some 429) (Some 7000) true None None None (-1))
  in
  h_retry_out "b neg" r2 state attempt;
  h_hook None;
  let r3 =
    Compaction_exec.retry_with_hook ops ~session_id:"ses_r" ~agent:"build"
      ~model ~retry_state:state ~retry_attempt:attempt
      (h_perr_simple "timeout" "t" true)
  in
  h_retry_out "c hooknone" r3 state attempt;
  let state2 = Session_runner.fresh_retry_state () in
  let attempt2 = ref 1 in
  h_hook (Some 3000);
  let r4 =
    Compaction_exec.retry_with_hook ops ~session_id:"ses_r" ~agent:"build"
      ~model ~retry_state:state2 ~retry_attempt:attempt2
      (h_perr_simple "timeout" "t" false)
  in
  h_retry_out "d flip" r4 state2 attempt2;
  h_hook (Some (-5));
  let r5 =
    Compaction_exec.retry_with_hook ops ~session_id:"ses_r" ~agent:"build"
      ~model ~retry_state:state2 ~retry_attempt:attempt2
      (h_perr_simple "timeout" "t" false)
  in
  h_retry_out "e noflip" r5 state2 attempt2;
  let state3 = Session_runner.fresh_retry_state () in
  let attempt3 = ref 1 in
  let r6 =
    Compaction_exec.retry_with_hook ops ~session_id:"ses_r" ~agent:"build"
      ~model ~retry_state:state3 ~retry_attempt:attempt3
      (h_perr_simple "network" "self-signed certificate" true)
  in
  h_retry_out "f cert" r6 state3 attempt3;
  h_hook (Some 1234);
  let r7 =
    Compaction_exec.retry_with_hook ops ~session_id:"ses_r" ~agent:"build"
      ~model ~retry_state:state3 ~retry_attempt:attempt3
      (h_perr "network" "conn refused" None None true (Some "ENOTFOUND") None
         None (-1))
  in
  h_retry_out "g unreach" r7 state3 attempt3;
  let state4 = Session_runner.fresh_retry_state () in
  state4.general <- 10;
  let attempt4 = ref 1 in
  let r8 =
    Compaction_exec.retry_with_hook ops ~session_id:"ses_r" ~agent:"build"
      ~model ~retry_state:state4 ~retry_attempt:attempt4
      (h_perr_simple "internal" "boom" true)
  in
  h_retry_out "h general10" r8 state4 attempt4;
  h_classify_out "rate-limit f" (ops.classify_error (h_perr_simple "rate-limit" "x" false));
  h_classify_out "rate-limit t" (ops.classify_error (h_perr_simple "rate-limit" "x" true));
  h_classify_out "transport t" (ops.classify_error (h_perr_simple "provider.transport" "x" true));
  h_classify_out "transport f" (ops.classify_error (h_perr_simple "provider.transport" "x" false));
  h_classify_out "unknown f" (ops.classify_error (h_perr_simple "unknown" "x" false));
  h_classify_out "timeout f" (ops.classify_error (h_perr_simple "timeout" "x" false));
  h_classify_out "weird t" (ops.classify_error (h_perr_simple "weird-type" "x" true));
  h_classify_out "internal f" (ops.classify_error (h_perr_simple "internal" "x" false));
  h_classify_mode 1;
  h_classify "custom" true;
  h_classify "timeout" false;
  h_classify_out "table custom f" (ops.classify_error (h_perr_simple "custom" "x" false));
  h_classify_out "table timeout t" (ops.classify_error (h_perr_simple "timeout" "x" true));
  h_classify_out "table other t" (ops.classify_error (h_perr_simple "other" "x" true));
  h_dump ()

let sc_02_lists () =
  h_begin "lists";
  let root = h_sess "ses_root" in
  h_sess_times root 1000 None None None;
  let sa = h_sess "ses_a" in
  h_sess_parent sa "ses_root";
  h_sess_agent sa "coder";
  h_sess_title sa (h_repeat "T" 130);
  h_sess_times sa 100 None None None;
  let sb = h_sess "ses_b" in
  h_sess_parent sb "ses_root";
  h_sess_times sb 200 None None (Some 50);
  let saut = h_sess "ses_aut_x" in
  h_sess_parent saut "ses_root";
  h_sess_times saut 300 None None None;
  let sc = h_sess "ses_c" in
  h_sess_parent sc "ses_root";
  h_sess_times sc 400 None None None;
  let marker = ref [] in
  h_ftext marker "childID" "ses_c";
  h_fbool marker "structured" true;
  let cmeta = ref [] in
  h_fobj cmeta "codemodeAgent" marker;
  h_sess_meta sc cmeta;
  let sd = h_sess "ses_d" in
  h_sess_parent sd "ses_root";
  h_sess_times sd 500 None None None;
  let se = h_sess "ses_e" in
  h_sess_parent se "ses_root";
  h_sess_times se 600 (Some 1000) (Some 500) None;
  let sf = h_sess "ses_f" in
  h_sess_parent sf "ses_root";
  h_sess_times sf 700 None None None;
  let sg = h_sess "ses_g" in
  h_sess_parent sg "ses_f";
  h_sess_times sg 800 None None None;
  let sh = h_sess "ses_h" in
  h_sess_parent sh "ses_root";
  h_sess_times sh 900 None None None;
  let f1 = ref [] in
  h_ftext f1 "kind" "subagent";
  h_ftext f1 "sessionID" "ses_root";
  h_ftext f1 "childSessionID" "ses_d";
  h_bg f1;
  let f2 = ref [] in
  h_ftext f2 "kind" "shell";
  h_ftext f2 "sessionID" "ses_root";
  h_ftext f2 "command" (h_repeat "x" 250);
  h_ftext f2 "id" "bg1";
  h_bg f2;
  let f3 = ref [] in
  h_ftext f3 "kind" "video";
  h_ftext f3 "sessionID" "ses_root";
  h_ftext f3 "path" "/v.mp4";
  h_fint f3 "extra" 7;
  h_bg f3;
  let f4 = ref [] in
  h_ftext f4 "kind" "video";
  h_ftext f4 "sessionID" "ses_root";
  h_bg f4;
  let f5 = ref [] in
  h_ftext f5 "kind" "note";
  h_ftext f5 "sessionID" "ses_root";
  h_ftext f5 "text" "hi";
  h_bg f5;
  let f6 = ref [] in
  h_ftext f6 "kind" "shell";
  h_ftext f6 "sessionID" "ses_other";
  h_ftext f6 "command" "rm";
  h_bg f6;
  let f7 = ref [] in
  h_ftext f7 "sessionID" "ses_root";
  h_ftext f7 "command" "x";
  h_bg f7;
  h_bg_raw (Message.String "raw");
  let f8 = ref [] in
  h_ftext f8 "kind" "shell";
  h_ftext f8 "sessionID" "ses_g";
  h_ftext f8 "command" "make";
  h_bg f8;
  let t = ensure_t () in
  h_jsons_out "background" (Compaction_exec.collect_background t "ses_root");
  h_jsons_out "subagents" (Compaction_exec.collect_subagents t "ses_root");
  let lists = ref (Compaction_exec.collect_lists t "ses_root" ()) in
  h_fields_out "lists" lists;
  h_inbox "ses_root" "in1" "user" "steer" 0;
  h_inbox "ses_root" "in2" "compaction" "queue" 1;
  h_inbox "ses_root" "in3" "move" "steer" 2;
  h_inbox "ses_root" "in4" "synthetic" "queue" 3;
  h_inbox "ses_root" "in5" "bogus" "bogus" 4;
  h_plan_items_out "planitems" (Compaction_exec.plan_items t "ses_root");
  h_dump ()

let sc_02b_lists_cap () =
  h_begin "lists_cap";
  let root = h_sess "ses_root" in
  h_sess_times root 1000 None None None;
  for i = 0 to 24 do
    let f = ref [] in
    h_ftext f "kind" "shell";
    h_ftext f "sessionID" "ses_root";
    h_ftext f "command" ("cmd" ^ string_of_int i);
    h_bg f
  done;
  for j = 0 to 14 do
    let sid = "ses_k" ^ string_of_int j in
    let c = h_sess sid in
    h_sess_parent c "ses_root";
    h_sess_times c (100 + j) None None None
  done;
  let t = ensure_t () in
  h_jsons_out "background" (Compaction_exec.collect_background t "ses_root");
  h_jsons_out "subagents" (Compaction_exec.collect_subagents t "ses_root");
  h_dump ()

let sc_03_exec_missing () =
  h_begin "exec_missing";
  let o = h_execute "ses_missing" "auto" None None false false in
  h_outcome o;
  h_dump ()

let sc_04_exec_nothing () =
  h_begin "exec_nothing";
  let s = h_sess "ses_n" in
  h_model "prov" "m1" None 10000 0 1000 false None None;
  h_sess_table "ses_n" (Some (h_model_ref "prov" "m1" None));
  h_now 100000;
  let a1 = h_msg s "a1" "assistant" 1000 in
  h_mmodel s a1 "prov" "m1" None;
  h_mtokens s a1 9000 100 0 0 0;
  h_est "a1" 100 100;
  h_settings false 15 true;
  h_sub "noauto";
  let o1 = h_execute "ses_n" "auto" None None false false in
  h_outcome o1;
  h_settings true 15 true;
  h_sub "due-nothing";
  let o2 = h_execute "ses_n" "auto" None None false false in
  h_outcome o2;
  h_dump ()

let sc_05_exec_auto_ok () =
  h_begin "exec_auto_ok";
  let _s = h_base_session "ses_ok" in
  h_has_stream true;
  let deltas = ref [] in
  h_strs_push deltas "## Objective\n";
  h_strs_push deltas "Did ";
  h_stream_ok (h_summary_text ()) (Some (h_recorded 100 50 5 10 5 0.25)) deltas;
  let o = h_execute "ses_ok" "auto" None None false false in
  h_outcome o;
  h_dump ()

let sc_06_exec_nudge () =
  h_begin "exec_nudge";
  let _s = h_base_session "ses_nu" in
  h_has_stream true;
  let deltas = ref [] in
  h_stream_ok "not a summary" (Some (h_recorded 10 5 0 0 0 0.5)) deltas;
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let o = h_execute "ses_nu" "auto" None None false false in
  h_outcome o;
  h_dump ()

let sc_07_exec_rejected_empty () =
  h_begin "exec_rejected_empty";
  let _s = h_base_session "ses_re" in
  h_has_stream true;
  let deltas = ref [] in
  h_stream_ok "" (Some (h_recorded 10 5 0 0 0 0.5)) deltas;
  h_stream_ok "   " (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let o = h_execute "ses_re" "auto" None None false false in
  h_outcome o;
  h_dump ()

let sc_08_exec_rejected_template () =
  h_begin "exec_rejected_template";
  let _s = h_base_session "ses_rt" in
  h_has_stream true;
  let deltas = ref [] in
  h_stream_ok "hello world" (Some (h_recorded 10 5 0 0 0 0.5)) deltas;
  h_stream_ok "still not a summary" (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let o = h_execute "ses_rt" "auto" None None false false in
  h_outcome o;
  h_dump ()

let sc_09_exec_error_norm () =
  h_begin "exec_error_norm";
  h_sub "rate-limit";
  let _s1 = h_base_session "ses_e1" in
  h_has_stream true;
  h_hook None;
  h_stream_err (h_perr_simple "rate-limit" "slow down" false)
    (Some (h_recorded 5 0 0 0 0 0.1));
  let o1 = h_execute "ses_e1" "auto" None None false false in
  h_outcome o1;
  h_dump ();
  reset ();
  h_sub "auth";
  let _s2 = h_base_session "ses_e2" in
  h_has_stream true;
  h_stream_err (h_perr_simple "auth" "bad key" false) None;
  let o2 = h_execute "ses_e2" "auto" None None false false in
  h_outcome o2;
  h_dump ();
  reset ();
  h_sub "context-overflow-resend";
  let _s3 = h_base_session "ses_e3" in
  h_has_stream true;
  let deltas = ref [] in
  h_flatten (Some "flattened conversation");
  h_stream_err (h_perr_simple "context-overflow" "too big" false)
    (Some (h_recorded 5 0 0 0 0 0.1));
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let o3 = h_execute "ses_e3" "auto" None None false false in
  h_outcome o3;
  h_dump ()


let h_native_session sid =
  let s = h_sess sid in
  h_sess_model s "prov" "n1" None;
  h_model "prov" "n1" None 10000 0 1000 true None (Some "credN");
  h_sess_table sid (Some (h_model_ref "prov" "n1" None));
  h_settings true 15 true;
  h_now 100000;
  let u1 = h_msg s "u1" "user" 1000 in
  h_mtext s u1 ("u1 " ^ h_repeat "a" 37);
  let a1 = h_msg s "a1" "assistant" 2000 in
  h_mtext s a1 "ok";
  h_magent s a1 "build";
  h_mmodel s a1 "prov" "n1" None;
  h_mtokens s a1 9000 100 0 0 0;
  let u2 = h_msg s "u2" "user" 3000 in
  h_mtext s u2 ("u2 " ^ h_repeat "b" 37);
  let u3 = h_msg s "u3" "user" 4000 in
  h_mtext s u3 ("u3 " ^ h_repeat "c" 37);
  let u4 = h_msg s "u4" "user" 5000 in
  h_mtext s u4 ("u4 " ^ h_repeat "d" 37);
  h_est "u1" 100 100;
  h_est "a1" 100 100;
  h_est "u2" 100 100;
  h_est "u3" 100 100;
  h_est "u4" 100 100;
  s

let est_big () =
  h_est "u1" 5000 5000;
  h_est "a1" 5000 5000;
  h_est "u2" 5000 5000;
  h_est "u3" 5000 5000;
  h_est "u4" 5000 5000

let sc_10_deliver_shrink () =
  h_begin "deliver_shrink";
  let _s = h_base_session "ses_sh" in
  est_big ();
  h_has_stream true;
  h_flatten (Some "T1");
  h_flatten (Some "T2");
  h_flatten (Some "T3");
  h_flatten (Some "T4");
  h_flatten (Some "T5");
  for _i = 1 to 5 do
    h_stream_err (h_perr_simple "payload-too-large" "too large" false)
      (Some (h_recorded 1 0 0 0 0 0.1))
  done;
  let o = h_execute "ses_sh" "auto" None None false false in
  h_outcome o;
  h_dump ()

let sc_11_flatten_none () =
  h_begin "flatten_none";
  h_sub "without-tail-fallback";
  let _s1 = h_base_session "ses_f1" in
  est_big ();
  h_has_stream true;
  h_flatten None;
  let deltas = ref [] in
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let o1 = h_execute "ses_f1" "auto" None None false false in
  h_outcome o1;
  h_dump ();
  reset ();
  h_sub "overflow-cannot";
  let _s2 = h_base_session "ses_f2" in
  est_big ();
  h_has_stream true;
  h_flatten None;
  h_flatten None;
  let o2 = h_execute "ses_f2" "overflow" None None false false in
  h_outcome o2;
  h_dump ();
  reset ();
  h_sub "shrink-none";
  let _s3 = h_base_session "ses_f3" in
  est_big ();
  h_has_stream true;
  h_flatten (Some "T1");
  h_flatten None;
  h_stream_err (h_perr_simple "payload-too-large" "too large" false)
    (Some (h_recorded 1 0 0 0 0 0.1));
  let o3 = h_execute "ses_f3" "auto" None None false false in
  h_outcome o3;
  h_dump ()

let sc_12_media_retry () =
  h_begin "media_retry";
  h_sub "media";
  let _s1 = h_base_session "ses_m1" in
  h_has_stream true;
  h_flatten (Some "media transcript");
  h_stream_err (h_perr_simple "media-limit" "media too big" false)
    (Some (h_recorded 2 0 0 0 0 0.1));
  let deltas = ref [] in
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let o1 = h_execute "ses_m1" "auto" None None false false in
  h_outcome o1;
  h_dump ();
  reset ();
  h_sub "retry-ok";
  let _s2 = h_base_session "ses_m2" in
  h_has_stream true;
  h_hook (Some 1234);
  h_stream_err (h_perr_simple "internal" "boom" true)
    (Some (h_recorded 3 0 0 0 0 0.2));
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let o2 = h_execute "ses_m2" "auto" None None false false in
  h_outcome o2;
  h_dump ();
  reset ();
  h_sub "retry-refused";
  let _s3 = h_base_session "ses_m3" in
  h_has_stream true;
  h_hook None;
  h_stream_err (h_perr_simple "timeout" "slow" false) None;
  let o3 = h_execute "ses_m3" "auto" None None false false in
  h_outcome o3;
  h_dump ();
  reset ();
  h_sub "summarize-path";
  let _s4 = h_base_session "ses_m4" in
  h_sum_ok (h_summary_text ()) (Some (h_recorded 30 9 0 0 0 0.4));
  let o4 = h_execute "ses_m4" "auto" None None false false in
  h_outcome o4;
  h_dump ()

let sc_13_native () =
  h_begin "native";
  h_sub "ok";
  let _s1 = h_native_session "ses_nv1" in
  let items = ref [] in
  let f1 = ref [] in
  h_ftext f1 "type" "native";
  h_ftext f1 "data" "x";
  h_jobj items f1;
  h_native_ok items (Some (h_recorded 50 10 0 0 0 0.3));
  let o1 = h_execute "ses_nv1" "auto" None None false false in
  h_outcome o1;
  h_dump ();
  reset ();
  h_sub "too-large-text";
  let _s2 = h_native_session "ses_nv2" in
  h_flatten (Some "native transcript");
  h_native_err (h_perr_simple "payload-too-large" "too large" false)
    (Some (h_recorded 1 0 0 0 0 0.1));
  let items2 = ref [] in
  h_jtext items2 "nv2";
  h_native_ok items2 (Some (h_recorded 50 10 0 0 0 0.3));
  let o2 = h_execute "ses_nv2" "auto" None None false false in
  h_outcome o2;
  h_dump ();
  reset ();
  h_sub "too-large-none";
  let _s3 = h_native_session "ses_nv3" in
  h_flatten None;
  h_native_err (h_perr_simple "payload-too-large" "too large" false) None;
  let o3 = h_execute "ses_nv3" "auto" None None false false in
  h_outcome o3;
  h_dump ();
  reset ();
  h_sub "shrink-exhaust";
  let _s4 = h_native_session "ses_nv4" in
  h_flatten (Some "N1");
  h_flatten (Some "N2");
  h_flatten (Some "N3");
  h_flatten (Some "N4");
  for _i = 1 to 5 do
    h_native_err (h_perr_simple "context-overflow" "too big" false)
      (Some (h_recorded 1 0 0 0 0 0.1))
  done;
  let o4 = h_execute "ses_nv4" "auto" None None false false in
  h_outcome o4;
  h_dump ();
  reset ();
  h_sub "retry";
  let _s5 = h_native_session "ses_nv5" in
  h_hook (Some 777);
  h_native_err (h_perr_simple "internal" "boom" true)
    (Some (h_recorded 3 0 0 0 0 0.2));
  let items5 = ref [] in
  h_jtext items5 "nv5";
  h_native_ok items5 (Some (h_recorded 50 10 0 0 0 0.3));
  let o5 = h_execute "ses_nv5" "auto" None None false false in
  h_outcome o5;
  h_dump ();
  reset ();
  h_sub "media-none";
  let _s6 = h_native_session "ses_nv6" in
  h_flatten None;
  h_native_err (h_perr_simple "media-limit" "media too big" false) None;
  let o6 = h_execute "ses_nv6" "auto" None None false false in
  h_outcome o6;
  h_dump ()

let sc_14_held_execute () =
  h_begin "held_execute";
  h_sub "valid";
  let s1 = h_base_session "ses_h1" in
  let fp1 = h_fingerprint_prefix s1 4 in
  let held1 = h_held_new "ses_h1" "u4" fp1 100000 (Some "u1") in
  let meta1 = ref [] in
  h_fint meta1 "x" 1;
  h_held_ok held1 (h_summary_text ()) meta1;
  h_held_usage held1 (h_recorded 7 3 0 0 0 0.1);
  let o1 = h_execute "ses_h1" "auto" None (Some held1) false false in
  h_outcome o1;
  h_dump ();
  reset ();
  h_sub "badfp";
  let _s2 = h_base_session "ses_h2" in
  let held2 = h_held_new "ses_h2" "u4" "badfp" 100000 (Some "u1") in
  let meta2 = ref [] in
  h_held_ok held2 (h_summary_text ()) meta2;
  h_has_stream true;
  let deltas = ref [] in
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let o2 = h_execute "ses_h2" "auto" None (Some held2) false false in
  h_outcome o2;
  h_dump ();
  reset ();
  h_sub "tail-big";
  let s3 = h_base_session "ses_h3" in
  let fp3 = h_fingerprint_prefix s3 4 in
  let held3 = h_held_new "ses_h3" "u4" fp3 10 (Some "u1") in
  let meta3 = ref [] in
  h_held_ok held3 (h_summary_text ()) meta3;
  h_has_stream true;
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let o3 = h_execute "ses_h3" "auto" None (Some held3) false false in
  h_outcome o3;
  h_dump ();
  reset ();
  h_sub "result-err";
  let s4 = h_base_session "ses_h4" in
  let fp4 = h_fingerprint_prefix s4 4 in
  let held4 = h_held_new "ses_h4" "u4" fp4 100000 (Some "u1") in
  h_held_err held4 "compaction.failed" "bg failed";
  h_has_stream true;
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let o4 = h_execute "ses_h4" "auto" None (Some held4) false false in
  h_outcome o4;
  h_dump ();
  reset ();
  h_sub "result-none";
  let s5 = h_base_session "ses_h5" in
  let fp5 = h_fingerprint_prefix s5 4 in
  let held5 = h_held_new "ses_h5" "u4" fp5 100000 (Some "u1") in
  h_has_stream true;
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let o5 = h_execute "ses_h5" "auto" None (Some held5) false false in
  h_outcome o5;
  h_dump ();
  reset ();
  h_sub "native-held";
  let s6 = h_native_session "ses_h6" in
  let fp6 = h_fingerprint_prefix s6 4 in
  let held6 = h_held_new "ses_h6" "u4" fp6 100000 (Some "u1") in
  let meta6 = ref [] in
  h_held_ok held6 (h_summary_text ()) meta6;
  let items6 = ref [] in
  h_jtext items6 "nv6";
  h_native_ok items6 (Some (h_recorded 50 10 0 0 0 0.3));
  let o6 = h_execute "ses_h6" "auto" None (Some held6) false false in
  h_outcome o6;
  h_dump ()

let sc_15_exec_variants () =
  h_begin "exec_variants";
  h_sub "manual-input";
  let _s1 = h_base_session "ses_v1" in
  h_has_stream true;
  let deltas = ref [] in
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let o1 = h_execute "ses_v1" "manual" (Some "in9") None false false in
  h_outcome o1;
  h_dump ();
  reset ();
  h_sub "force";
  let s2 = h_sess "ses_v2" in
  h_model "prov" "m1" None 10000 0 1000 false None (Some "cred1");
  h_sess_table "ses_v2" (Some (h_model_ref "prov" "m1" None));
  h_settings true 15 true;
  h_now 100000;
  let v2u1 = h_msg s2 "u1" "user" 1000 in
  h_mtext s2 v2u1 ("u1 " ^ h_repeat "a" 37);
  let v2u2 = h_msg s2 "u2" "user" 2000 in
  h_mtext s2 v2u2 ("u2 " ^ h_repeat "b" 37);
  h_est "u1" 100 100;
  h_est "u2" 100 100;
  h_has_stream true;
  let o2a = h_execute "ses_v2" "auto" None None false false in
  h_outcome o2a;
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let o2b = h_execute "ses_v2" "auto" None None false true in
  h_outcome o2b;
  h_dump ();
  reset ();
  h_sub "overflow";
  let _s3 = h_base_session "ses_v3" in
  h_has_stream true;
  h_flatten (Some "ov transcript");
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let o3 = h_execute "ses_v3" "overflow" None None false false in
  h_outcome o3;
  h_dump ();
  reset ();
  h_sub "swap-remove";
  let _s4 = h_base_session "ses_v4" in
  h_has_stream true;
  h_stream_ok_x (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas 0 2 (-1) (-1);
  let o4 = h_execute "ses_v4" "auto" None None false false in
  h_outcome o4;
  h_dump ();
  reset ();
  h_sub "swap-replace";
  let _s5 = h_base_session "ses_v5" in
  let sw = h_swap_sess "ses_v5" in
  h_swap_model sw "prov" "m1" None;
  let z1 = h_msg sw "z1" "user" 1000 in
  h_mtext sw z1 "swapped in";
  h_has_stream true;
  h_stream_ok_x (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas 0 1 0 (-1);
  let o5 = h_execute "ses_v5" "auto" None None false false in
  h_outcome o5;
  h_dump ();
  reset ();
  h_sub "running-meta-concat";
  let s6 = h_base_session "ses_v6" in
  let c1 = h_msg s6 "c1" "compaction" 6000 in
  h_mstatus_running s6 c1 "";
  let cmeta = ref [] in
  h_fint cmeta "a" 1;
  h_mmeta s6 c1 cmeta;
  h_jobs true;
  let bgf = ref [] in
  h_ftext bgf "kind" "shell";
  h_ftext bgf "sessionID" "ses_v6";
  h_ftext bgf "command" "make";
  h_bg bgf;
  h_has_stream true;
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let o6 = h_execute "ses_v6" "manual" (Some "c1") None true false in
  h_outcome o6;
  h_dump ()

let sc_16_checkpoint () =
  h_begin "checkpoint";
  let s = h_sess "ses_ck" in
  h_model "prov" "m1" None 10000 0 1000 false None (Some "cred1");
  h_sess_table "ses_ck" (Some (h_model_ref "prov" "m1" None));
  h_settings true 15 true;
  h_now 100000;
  let u0 = h_msg s "u0" "user" 500 in
  h_mtext s u0 "old question";
  let c0 = h_msg s "c0" "compaction" 600 in
  h_mstatus_completed_nomodel s c0 "prev summary";
  let bgitems = ref [] in
  let bgf = ref [] in
  h_ftext bgf "kind" "shell";
  h_ftext bgf "sessionID" "ses_ck";
  h_ftext bgf "command" "make";
  h_jobj bgitems bgf;
  let cmeta = ref [] in
  h_ftext cmeta "keepID" "u0";
  h_farr cmeta "background" bgitems;
  h_mmeta s c0 cmeta;
  let u1 = h_msg s "u1" "user" 1000 in
  h_mtext s u1 ("u1 " ^ h_repeat "a" 37);
  let a1 = h_msg s "a1" "assistant" 2000 in
  h_mtext s a1 "ok";
  h_magent s a1 "build";
  h_mmodel s a1 "prov" "m1" None;
  h_mtokens s a1 9000 100 0 0 0;
  let u2 = h_msg s "u2" "user" 3000 in
  h_mtext s u2 ("u2 " ^ h_repeat "b" 37);
  let u3 = h_msg s "u3" "user" 4000 in
  h_mtext s u3 ("u3 " ^ h_repeat "c" 37);
  let u4 = h_msg s "u4" "user" 5000 in
  h_mtext s u4 ("u4 " ^ h_repeat "d" 37);
  h_est "u0" 100 100;
  h_est "c0" 100 100;
  h_est "u1" 100 100;
  h_est "a1" 100 100;
  h_est "u2" 100 100;
  h_est "u3" 100 100;
  h_est "u4" 100 100;
  h_has_stream true;
  let deltas = ref [] in
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let o1 = h_execute "ses_ck" "auto" None None false false in
  h_outcome o1;
  h_sub "second";
  h_stream_ok (h_summary_text ()) (Some (h_recorded 21 8 0 0 0 0.5)) deltas;
  let o2 = h_execute "ses_ck" "manual" None None false false in
  h_outcome o2;
  h_dump ()

let sc_17_system_tools () =
  h_begin "system_tools";
  h_sub "anchor";
  let s1 = h_sess "ses_st1" in
  h_model "prov" "m1" None 10000 0 1000 false None (Some "cred1");
  let sys1 = ref [] in
  h_strs_push sys1 "You are helpful.";
  let tools1 = ref [] in
  h_strs_push tools1 "read";
  h_strs_push tools1 "write";
  h_sess_table_full "ses_st1" (Some (h_model_ref "prov" "m1" None)) sys1 tools1;
  h_settings true 15 true;
  h_now 100000;
  let u1 = h_msg s1 "u1" "user" 1000 in
  h_mtext s1 u1 ("u1 " ^ h_repeat "a" 37);
  let a1 = h_msg s1 "a1" "assistant" 2000 in
  h_mtext s1 a1 "ok";
  h_magent s1 a1 "build";
  h_mmodel s1 a1 "prov" "m1" None;
  h_mtokens s1 a1 9000 100 0 0 0;
  let u2 = h_msg s1 "u2" "user" 3000 in
  h_mtext s1 u2 ("u2 " ^ h_repeat "b" 37);
  let u3 = h_msg s1 "u3" "user" 4000 in
  h_mtext s1 u3 ("u3 " ^ h_repeat "c" 37);
  let u4 = h_msg s1 "u4" "user" 5000 in
  h_mtext s1 u4 ("u4 " ^ h_repeat "d" 37);
  h_est "u1" 100 100;
  h_est "a1" 100 100;
  h_est "u2" 100 100;
  h_est "u3" 100 100;
  h_est "u4" 100 100;
  h_has_stream true;
  let deltas = ref [] in
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let o1 = h_execute "ses_st1" "auto" None None false false in
  h_outcome o1;
  h_dump ();
  reset ();
  h_sub "noanchor";
  let s2 = h_sess "ses_st2" in
  h_model "prov" "m1" None 10000 0 1000 false None (Some "cred1");
  let sys2 = ref [] in
  h_strs_push sys2 (h_repeat "s" 4000);
  let tools2 = ref [] in
  h_strs_push tools2 (h_repeat "t" 2000);
  h_sess_table_full "ses_st2" (Some (h_model_ref "prov" "m1" None)) sys2 tools2;
  h_settings true 15 true;
  h_now 100000;
  let w1 = h_msg s2 "u1" "user" 1000 in
  h_mtext s2 w1 ("u1 " ^ h_repeat "a" 37);
  let w2 = h_msg s2 "u2" "user" 2000 in
  h_mtext s2 w2 ("u2 " ^ h_repeat "b" 37);
  h_est "u1" 100 100;
  h_est "u2" 100 100;
  h_has_stream true;
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let o2 = h_execute "ses_st2" "manual" None None false false in
  h_outcome o2;
  h_dump ()


let sc_20_compact_admit () =
  h_begin "compact_admit";
  let _s = h_base_session "ses_c1" in
  h_has_stream true;
  let deltas = ref [] in
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let adm = h_compact "ses_c1" None "steer" in
  h_admission adm;
  h_dump ()

let sc_21_compact_conflicts () =
  h_begin "compact_conflicts";
  h_sub "msg-owned";
  let _s1 = h_base_session "ses_cc1" in
  let adm1 = h_compact "ses_cc1" (Some "u1") "steer" in
  h_admission adm1;
  h_dump ();
  reset ();
  h_sub "inbox-owned";
  let _s2 = h_base_session "ses_cc2" in
  h_inbox "ses_cc2" "x1" "user" "steer" 0;
  let adm2 = h_compact "ses_cc2" (Some "x1") "steer" in
  h_admission adm2;
  h_dump ();
  reset ();
  h_sub "idempotent";
  let _s3 = h_base_session "ses_cc3" in
  h_active "ses_cc3" None;
  let adm3 = h_compact "ses_cc3" (Some "c9") "queue" in
  h_admission adm3;
  let adm4 = h_compact "ses_cc3" (Some "c9") "steer" in
  h_admission adm4;
  h_dump ();
  reset ();
  h_sub "notfound";
  let adm5 = h_compact "ses_missing" None "steer" in
  h_admission adm5;
  h_dump ();
  reset ();
  h_sub "pending";
  let _s6 = h_base_session "ses_cc6" in
  h_inbox "ses_cc6" "p1" "compaction" "queue" 5;
  h_has_stream true;
  let deltas = ref [] in
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let adm6 = h_compact "ses_cc6" None "steer" in
  h_admission adm6;
  h_dump ()

let sc_22_drain_plans () =
  h_begin "drain_plans";
  h_sub "queued-user-blocks";
  let _s1 = h_base_session "ses_d1" in
  h_inbox "ses_d1" "uq" "user" "queue" 0;
  h_inbox "ses_d1" "cq" "compaction" "queue" 1;
  h_has_stream true;
  let deltas = ref [] in
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  h_wake "ses_d1" Session_runner.Promotable_input;
  h_dump ();
  reset ();
  h_sub "steer-user-vs-steer-compaction";
  let _s2 = h_base_session "ses_d2" in
  h_inbox "ses_d2" "us" "user" "steer" 0;
  h_inbox "ses_d2" "cs" "compaction" "steer" 1;
  h_has_stream true;
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  h_wake "ses_d2" Session_runner.Promotable_input;
  h_dump ();
  reset ();
  h_sub "steer-move-blocks";
  let _s3 = h_base_session "ses_d3" in
  h_inbox "ses_d3" "ms" "move" "steer" 0;
  h_inbox "ses_d3" "cs" "compaction" "steer" 1;
  h_has_stream true;
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  h_wake "ses_d3" Session_runner.Promotable_input;
  h_dump ();
  reset ();
  h_sub "two-compactions";
  let _s4 = h_base_session "ses_d4" in
  h_inbox "ses_d4" "c1" "compaction" "steer" 0;
  h_inbox "ses_d4" "c2" "compaction" "queue" 1;
  h_has_stream true;
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  h_stream_ok (h_summary_text ()) (Some (h_recorded 21 8 0 0 0 0.5)) deltas;
  h_wake "ses_d4" Session_runner.Promotable_input;
  h_dump ();
  reset ();
  h_sub "queued-compaction-only";
  let _s5 = h_base_session "ses_d5" in
  h_inbox "ses_d5" "cq" "compaction" "queue" 0;
  h_has_stream true;
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  h_wake "ses_d5" Session_runner.Promotable_input;
  h_dump ()

let sc_23_wake_reenter () =
  h_begin "wake_reenter";
  h_sub "reenter-wake";
  let _s1 = h_base_session "ses_w1" in
  h_has_stream true;
  let deltas = ref [] in
  h_stream_ok_x (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas 1 0 (-1) (-1);
  let adm1 = h_compact "ses_w1" None "steer" in
  h_admission adm1;
  h_dump ();
  reset ();
  h_sub "reenter-auto";
  let _s2 = h_base_session "ses_w2" in
  h_has_stream true;
  h_stream_ok_x (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas 3 0 (-1) (-1);
  let o2 = h_run_trigger "ses_w2" "auto" in
  h_outcome o2;
  h_dump ();
  reset ();
  h_sub "widest";
  let _s3 = h_base_session "ses_w3" in
  h_active "ses_w3" (Some Session_runner.Promotable_steer);
  h_wake "ses_w3" Session_runner.Promotable_input;
  h_wake "ses_w3" Session_runner.Promotable_steer;
  h_dump ();
  reset ();
  h_sub "active-guard";
  let _s4 = h_base_session "ses_w4" in
  h_active "ses_w4" None;
  let o4 = h_run_trigger "ses_w4" "auto" in
  h_outcome o4;
  h_dump ();
  reset ();
  h_sub "wake-missing";
  h_wake "ses_missing" Session_runner.Promotable_input;
  h_dump ()

let sc_24_revert () =
  h_begin "revert";
  h_sub "truncate";
  let s1 = h_base_session "ses_rv1" in
  h_sess_revert s1 "u3";
  h_inbox "ses_rv1" "keep1" "user" "queue" 2;
  h_inbox "ses_rv1" "drop1" "user" "queue" 4;
  h_has_stream true;
  let deltas = ref [] in
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let adm1 = h_compact "ses_rv1" None "steer" in
  h_admission adm1;
  h_dump ();
  reset ();
  h_sub "revert-active";
  let s2 = h_base_session "ses_rv2" in
  h_sess_revert s2 "u3";
  h_deep_active "ses_rv2";
  h_has_stream true;
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let adm2 = h_compact "ses_rv2" None "steer" in
  h_admission adm2;
  h_dump ()

let sc_25_run_trigger_held () =
  h_begin "run_trigger_held";
  h_sub "held-ok";
  let s1 = h_base_session "ses_t1" in
  let fp1 = h_fingerprint_prefix s1 4 in
  let held1 = h_held_new "ses_t1" "u4" fp1 100000 (Some "u1") in
  let meta1 = ref [] in
  h_held_ok held1 (h_summary_text ()) meta1;
  h_held_usage held1 (h_recorded 7 3 0 0 0 0.1);
  let o1 = h_run_trigger "ses_t1" "auto" in
  h_outcome o1;
  h_dump ();
  reset ();
  h_sub "held-restored";
  let s2 = h_sess "ses_t2" in
  h_model "prov" "m1" None 10000 0 1000 false None (Some "cred1");
  h_sess_table "ses_t2" (Some (h_model_ref "prov" "m1" None));
  h_settings true 15 true;
  h_now 100000;
  let t2u1 = h_msg s2 "u1" "user" 1000 in
  h_mtext s2 t2u1 ("u1 " ^ h_repeat "a" 37);
  let t2u2 = h_msg s2 "u2" "user" 2000 in
  h_mtext s2 t2u2 ("u2 " ^ h_repeat "b" 37);
  h_est "u1" 100 100;
  h_est "u2" 100 100;
  let fp2 = h_fingerprint_prefix s2 1 in
  let held2 = h_held_new "ses_t2" "u2" fp2 100000 (Some "u1") in
  let meta2 = ref [] in
  h_held_ok held2 (h_summary_text ()) meta2;
  let o2 = h_run_trigger "ses_t2" "auto" in
  h_outcome o2;
  h_dump ();
  reset ();
  h_sub "held-lost-exn";
  let _s3 = h_base_session "ses_t3" in
  let held3 = h_held_new "ses_t3" "u4" "badfp" 100000 (Some "u1") in
  let meta3 = ref [] in
  h_held_ok held3 (h_summary_text ()) meta3;
  h_has_stream true;
  h_stream_raise "boom" (Some (h_recorded 5 0 0 0 0 0.1));
  let o3 = h_run_trigger "ses_t3" "auto" in
  h_outcome o3;
  h_dump ();
  reset ();
  h_sub "missing";
  let o4 = h_run_trigger "ses_missing" "auto" in
  h_outcome o4;
  h_dump ();
  reset ();
  h_sub "pending-wake-after";
  let _s5 = h_base_session "ses_t5" in
  h_inbox "ses_t5" "cq" "compaction" "steer" 5;
  h_has_stream true;
  let deltas = ref [] in
  h_stream_ok_x (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas 1 0 (-1) (-1);
  h_stream_ok (h_summary_text ()) (Some (h_recorded 21 8 0 0 0 0.5)) deltas;
  let o5 = h_run_trigger "ses_t5" "auto" in
  h_outcome o5;
  h_dump ()


let h_idle_session sid input_tokens u2_est =
  let s = h_sess sid in
  h_sess_model s "prov" "m1" None;
  h_model "prov" "m1" None 300000 0 1000 false None (Some "cred1");
  h_sess_table sid (Some (h_model_ref "prov" "m1" None));
  h_settings true 15 true;
  h_idle_flag true;
  h_now 100000;
  let u1 = h_msg s "u1" "user" 80000 in
  h_mtext s u1 ("u1 " ^ h_repeat "a" 37);
  let a1 = h_msg s "a1" "assistant" 90000 in
  h_mtext s a1 "ok";
  h_magent s a1 "build";
  h_mmodel s a1 "prov" "m1" None;
  h_mtokens s a1 input_tokens 100 0 0 0;
  let u2 = h_msg s "u2" "user" 95000 in
  h_mtext s u2 ("u2 " ^ h_repeat "b" 37);
  h_est "u1" 100 100;
  h_est "a1" 100 100;
  h_est "u2" u2_est u2_est;
  s

let sc_30_precompute_due () =
  h_begin "precompute_due";
  h_sub "due";
  let _s1 = h_idle_session "ses_p1" 250000 5000 in
  h_has_stream true;
  let deltas = ref [] in
  h_stream_ok (h_summary_text ()) (Some (h_recorded 11 4 0 0 0 0.2)) deltas;
  h_precompute "ses_p1" None None;
  wait_held "ses_p1";
  h_dump ();
  reset ();
  h_sub "estimate-param";
  let _s2 = h_idle_session "ses_p2" 210000 100 in
  h_has_stream true;
  h_stream_ok (h_summary_text ()) (Some (h_recorded 11 4 0 0 0 0.2)) deltas;
  h_precompute "ses_p2" (Some 255200) None;
  wait_held "ses_p2";
  h_dump ();
  reset ();
  h_sub "estimate-param-small";
  let _s3 = h_idle_session "ses_p3" 250000 5000 in
  h_precompute "ses_p3" (Some 100) None;
  h_dump ()

let h_split_none_session sid =
  let s = h_sess sid in
  h_sess_model s "prov" "m1" None;
  h_model "prov" "m1" None 300000 0 1000 false None (Some "cred1");
  h_sess_table sid (Some (h_model_ref "prov" "m1" None));
  h_settings true 15 true;
  h_idle_flag true;
  h_now 100000;
  let sys1 = h_msg s "sys1" "system" 80000 in
  h_mtext s sys1 "sys";
  let a1 = h_msg s "a1" "assistant" 90000 in
  h_mtext s a1 "ok";
  h_magent s a1 "build";
  h_mmodel s a1 "prov" "m1" None;
  h_mtokens s a1 250000 100 0 0 0;
  let u2 = h_msg s "u2" "user" 95000 in
  h_mtext s u2 ("u2 " ^ h_repeat "b" 37);
  h_est "sys1" 100 100;
  h_est "a1" 100 100;
  h_est "u2" 5000 5000;
  s

let h_add_anchor s aid tc tokens uid uch =
  let a = h_msg s aid "assistant" tc in
  h_mtext s a ("ok" ^ String.sub aid 1 (String.length aid - 1));
  h_magent s a "build";
  h_mmodel s a "prov" "m1" None;
  h_mtokens s a tokens 100 0 0 0;
  let u = h_msg s uid "user" (tc + 1000) in
  h_mtext s u (uid ^ " " ^ h_repeat uch 37);
  h_est aid 100 100;
  h_est uid 5000 5000

let sc_31_split_none_failures () =
  h_begin "split_none_failures";
  h_sub "split-none";
  let s1 = h_split_none_session "ses_s1" in
  h_precompute "ses_s1" None None;
  wait_held "ses_s1";
  h_dump ();
  h_sub "keep-same-anchor";
  h_precompute "ses_s1" None None;
  wait_held "ses_s1";
  h_dump ();
  h_sub "anchor-changed";
  h_add_anchor s1 "a2" 96000 255000 "u3" "c";
  h_has_stream true;
  let deltas = ref [] in
  h_stream_ok (h_summary_text ()) (Some (h_recorded 11 4 0 0 0 0.2)) deltas;
  h_precompute "ses_s1" None None;
  wait_held "ses_s1";
  h_dump ();
  reset ();
  h_sub "failures-two";
  let s2 = h_split_none_session "ses_s2" in
  h_precompute "ses_s2" None None;
  wait_held "ses_s2";
  h_add_anchor s2 "a2" 96000 255000 "u3" "c";
  h_has_stream true;
  h_stream_err (h_perr_simple "auth" "bad key" false) None;
  h_precompute "ses_s2" None None;
  wait_held "ses_s2";
  h_add_anchor s2 "a3" 98000 260000 "u4" "d";
  h_precompute "ses_s2" None None;
  wait_held "ses_s2";
  h_dump ()

let sc_32_precompute_guards () =
  h_begin "precompute_guards";
  h_sub "bg-off";
  let _s1 = h_idle_session "ses_g1" 250000 5000 in
  h_settings true 15 false;
  h_precompute "ses_g1" None None;
  h_dump ();
  reset ();
  h_sub "auto-off";
  let _s2 = h_idle_session "ses_g2" 250000 5000 in
  h_settings false 15 true;
  h_precompute "ses_g2" None None;
  h_dump ();
  reset ();
  h_sub "no-model";
  let s3 = h_sess "ses_g3" in
  h_model "prov" "m1" None 300000 0 1000 false None (Some "cred1");
  h_sess_table "ses_g3" (Some (h_model_ref "prov" "m1" None));
  h_settings true 15 true;
  h_idle_flag true;
  h_now 100000;
  let g3u1 = h_msg s3 "u1" "user" 80000 in
  h_mtext s3 g3u1 ("u1 " ^ h_repeat "a" 37);
  let g3a1 = h_msg s3 "a1" "assistant" 90000 in
  h_mtext s3 g3a1 "ok";
  h_mmodel s3 g3a1 "prov" "m1" None;
  h_mtokens s3 g3a1 250000 100 0 0 0;
  let g3u2 = h_msg s3 "u2" "user" 95000 in
  h_mtext s3 g3u2 ("u2 " ^ h_repeat "b" 37);
  h_est "u1" 100 100;
  h_est "a1" 100 100;
  h_est "u2" 5000 5000;
  h_precompute "ses_g3" None None;
  h_dump ();
  reset ();
  h_sub "native";
  let s4 = h_sess "ses_g4" in
  h_sess_model s4 "prov" "n1" None;
  h_model "prov" "n1" None 300000 0 1000 true None (Some "credN");
  h_sess_table "ses_g4" (Some (h_model_ref "prov" "n1" None));
  h_settings true 15 true;
  h_idle_flag true;
  h_now 100000;
  let g4u1 = h_msg s4 "u1" "user" 80000 in
  h_mtext s4 g4u1 ("u1 " ^ h_repeat "a" 37);
  let g4a1 = h_msg s4 "a1" "assistant" 90000 in
  h_mtext s4 g4a1 "ok";
  h_mmodel s4 g4a1 "prov" "n1" None;
  h_mtokens s4 g4a1 250000 100 0 0 0;
  let g4u2 = h_msg s4 "u2" "user" 95000 in
  h_mtext s4 g4u2 ("u2 " ^ h_repeat "b" 37);
  h_est "u1" 100 100;
  h_est "a1" 100 100;
  h_est "u2" 5000 5000;
  h_precompute "ses_g4" None None;
  h_dump ();
  reset ();
  h_sub "anchor0";
  let s5 = h_sess "ses_g5" in
  h_sess_model s5 "prov" "m1" None;
  h_model "prov" "m1" None 300000 0 1000 false None (Some "cred1");
  h_sess_table "ses_g5" (Some (h_model_ref "prov" "m1" None));
  h_settings true 15 true;
  h_idle_flag true;
  h_now 100000;
  let g5a1 = h_msg s5 "a1" "assistant" 90000 in
  h_mtext s5 g5a1 "ok";
  h_mmodel s5 g5a1 "prov" "m1" None;
  h_mtokens s5 g5a1 250000 100 0 0 0;
  let g5u1 = h_msg s5 "u1" "user" 95000 in
  h_mtext s5 g5u1 ("u1 " ^ h_repeat "a" 37);
  h_est "a1" 100 100;
  h_est "u1" 5000 5000;
  h_precompute "ses_g5" None None;
  h_dump ();
  reset ();
  h_sub "model-mismatch";
  let s6 = h_idle_session "ses_g6" 250000 5000 in
  h_mmodel s6 "a1" "prov" "other" None;
  h_precompute "ses_g6" (Some 260000) None;
  h_dump ();
  reset ();
  h_sub "expiry";
  let s7 = h_sess "ses_g7" in
  h_sess_model s7 "prov" "m1" None;
  h_model "prov" "m1" None 300000 0 1000 false (Some "5m") (Some "cred1");
  h_sess_table "ses_g7" (Some (h_model_ref "prov" "m1" None));
  h_settings true 15 true;
  h_idle_flag true;
  h_now 370000;
  let g7u1 = h_msg s7 "u1" "user" 80000 in
  h_mtext s7 g7u1 ("u1 " ^ h_repeat "a" 37);
  let g7a1 = h_msg s7 "a1" "assistant" 90000 in
  h_mtext s7 g7a1 "ok";
  h_mmodel s7 g7a1 "prov" "m1" None;
  h_mtokens s7 g7a1 250000 100 0 0 0;
  let g7u2 = h_msg s7 "u2" "user" 95000 in
  h_mtext s7 g7u2 ("u2 " ^ h_repeat "b" 37);
  h_est "u1" 100 100;
  h_est "a1" 100 100;
  h_est "u2" 5000 5000;
  h_precompute "ses_g7" None None;
  h_dump ();
  reset ();
  h_sub "not-due";
  let _s8 = h_idle_session "ses_g8" 210000 100 in
  h_precompute "ses_g8" None None;
  h_dump ()

let h_timer_session sid =
  let s = h_sess sid in
  h_sess_model s "prov" "m1" None;
  h_model "prov" "m1" None 300000 0 1000 false None (Some "cred1");
  h_sess_table sid (Some (h_model_ref "prov" "m1" None));
  h_settings true 15 true;
  h_idle_flag true;
  h_now 100000;
  let u1 = h_msg s "u1" "user" 80000 in
  h_mtext s u1 ("u1 " ^ h_repeat "a" 37);
  let u2 = h_msg s "u2" "user" 85000 in
  h_mtext s u2 ("u2 " ^ h_repeat "b" 37);
  let a1 = h_msg s "a1" "assistant" 90000 in
  h_mtext s a1 "ok";
  h_magent s a1 "build";
  h_mmodel s a1 "prov" "m1" None;
  h_mtokens s a1 210000 100 0 0 0;
  let u3 = h_msg s "u3" "user" 95000 in
  h_mtext s u3 ("u3 " ^ h_repeat "c" 37);
  h_est "u1" 100 100;
  h_est "u2" 100 100;
  h_est "a1" 100 100;
  h_est "u3" 100 100;
  s

let sc_33_idle_timer () =
  h_begin "idle_timer";
  h_sub "fire";
  let _s1 = h_timer_session "ses_i1" in
  h_has_stream true;
  let deltas = ref [] in
  h_stream_ok (h_summary_text ()) (Some (h_recorded 11 4 0 0 0 0.2)) deltas;
  h_precompute "ses_i1" None (Some (-1519900, Some "30m"));
  h_dump ();
  h_wait_timer "ses_i1";
  h_dump ();
  reset ();
  h_sub "cancel";
  let _s2 = h_timer_session "ses_i2" in
  h_precompute "ses_i2" None (Some (-1519900, Some "30m"));
  h_cancel_timer "ses_i2";
  h_wait_timer "ses_i2";
  h_dump ();
  reset ();
  h_sub "anchor-changed";
  let s3 = h_timer_session "ses_i3" in
  h_precompute "ses_i3" None (Some (-1519900, Some "30m"));
  let a2 = h_msg s3 "a2" "assistant" 96000 in
  h_mtext s3 a2 "ok2";
  h_magent s3 a2 "build";
  h_mmodel s3 a2 "prov" "m1" None;
  h_mtokens s3 a2 220000 100 0 0 0;
  h_est "a2" 100 100;
  h_wait_timer "ses_i3";
  h_dump ();
  reset ();
  h_sub "archived";
  let s4 = h_timer_session "ses_i4" in
  h_precompute "ses_i4" None (Some (-1519900, Some "30m"));
  h_sess_times s4 100000 None None (Some 99999);
  h_wait_timer "ses_i4";
  h_dump ();
  reset ();
  h_sub "model-changed";
  let s5 = h_timer_session "ses_i5" in
  h_precompute "ses_i5" None (Some (-1519900, Some "30m"));
  h_model "prov" "m2" None 300000 0 1000 false None (Some "cred2");
  h_sess_replace_model s5 "prov" "m2" None;
  h_wait_timer "ses_i5";
  h_dump ();
  reset ();
  h_sub "loc-changed";
  let s6 = h_timer_session "ses_i6" in
  h_precompute "ses_i6" None (Some (-1519900, Some "30m"));
  h_sess_replace_loc s6 "/other" None;
  h_wait_timer "ses_i6";
  h_dump ();
  reset ();
  h_sub "ttl-short";
  let _s7 = h_timer_session "ses_i7" in
  h_precompute "ses_i7" None (Some (-1519900, Some "5m"));
  h_dump ();
  reset ();
  h_sub "ttl-default";
  let _s8 = h_timer_session "ses_i8" in
  h_precompute "ses_i8" None (Some (50000, None));
  h_dump ();
  reset ();
  h_sub "ttl-zero";
  let _s9 = h_timer_session "ses_i9" in
  h_precompute "ses_i9" None (Some (-1519900, Some "0m"));
  h_dump ()

let sc_34_resume () =
  h_begin "resume";
  h_sub "expired-ok";
  let s1 = h_idle_session "ses_r1" 250000 5000 in
  let fp1 = h_fingerprint_prefix s1 2 in
  let held1 = h_held_new "ses_r1" "u2" fp1 100000 (Some "u1") in
  h_held_idle held1 "a1" 90000 95000;
  let meta1 = ref [] in
  h_held_ok held1 (h_summary_text ()) meta1;
  h_held_usage held1 (h_recorded 7 3 0 0 0 0.1);
  let r1 = h_resume "ses_r1" in
  h_bool_out "resume" r1;
  h_dump ();
  reset ();
  h_sub "not-expired";
  let s2 = h_idle_session "ses_r2" 250000 5000 in
  let fp2 = h_fingerprint_prefix s2 2 in
  let held2 = h_held_new "ses_r2" "u2" fp2 100000 (Some "u1") in
  h_held_idle held2 "a1" 90000 200000;
  let meta2 = ref [] in
  h_held_ok held2 (h_summary_text ()) meta2;
  let r2 = h_resume "ses_r2" in
  h_bool_out "resume" r2;
  h_dump ();
  reset ();
  h_sub "anchor-mismatch";
  let s3 = h_idle_session "ses_r3" 250000 5000 in
  let fp3 = h_fingerprint_prefix s3 2 in
  let held3 = h_held_new "ses_r3" "u2" fp3 100000 (Some "u1") in
  h_held_idle held3 "zzz" 90000 95000;
  let meta3 = ref [] in
  h_held_ok held3 (h_summary_text ()) meta3;
  let r3 = h_resume "ses_r3" in
  h_bool_out "resume" r3;
  h_dump ();
  reset ();
  h_sub "tail-big";
  let s4 = h_idle_session "ses_r4" 250000 200000 in
  let fp4 = h_fingerprint_prefix s4 2 in
  let held4 = h_held_new "ses_r4" "u2" fp4 100000 (Some "u1") in
  h_held_idle held4 "a1" 90000 95000;
  let meta4 = ref [] in
  h_held_ok held4 (h_summary_text ()) meta4;
  let r4 = h_resume "ses_r4" in
  h_bool_out "resume" r4;
  h_dump ();
  reset ();
  h_sub "exec-failed";
  let _s5 = h_idle_session "ses_r5" 250000 5000 in
  let held5 = h_held_new "ses_r5" "u2" "badfp" 100000 (Some "u1") in
  h_held_idle held5 "a1" 90000 95000;
  let meta5 = ref [] in
  h_held_ok held5 (h_summary_text ()) meta5;
  h_has_stream true;
  h_stream_err (h_perr_simple "auth" "bad key" false) None;
  let r5 = h_resume "ses_r5" in
  h_bool_out "resume" r5;
  h_dump ();
  reset ();
  h_sub "no-idle-window";
  let s6 = h_idle_session "ses_r6" 250000 5000 in
  let fp6 = h_fingerprint_prefix s6 2 in
  let held6 = h_held_new "ses_r6" "u2" fp6 100000 (Some "u1") in
  let meta6 = ref [] in
  h_held_ok held6 (h_summary_text ()) meta6;
  let r6 = h_resume "ses_r6" in
  h_bool_out "resume" r6;
  h_dump ()


let sc_40_exceptions () =
  h_begin "exceptions";
  h_sub "stream-raise";
  let _s1 = h_base_session "ses_x1" in
  h_has_stream true;
  h_stream_raise "boom" (Some (h_recorded 5 0 0 0 0 0.1));
  let o1 = h_execute "ses_x1" "auto" None None false false in
  h_outcome o1;
  h_dump ();
  reset ();
  h_sub "publish-started";
  let _s2 = h_base_session "ses_x2" in
  h_has_stream true;
  let deltas = ref [] in
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  h_publish_raise 0;
  let o2 = h_execute "ses_x2" "auto" None None false false in
  h_outcome o2;
  h_dump ();
  reset ();
  h_sub "publish-ended";
  let _s3 = h_base_session "ses_x3" in
  h_has_stream true;
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  h_publish_raise 1;
  let o3 = h_execute "ses_x3" "auto" None None false false in
  h_outcome o3;
  h_dump ();
  reset ();
  h_sub "persist-first";
  let _s4 = h_base_session "ses_x4" in
  h_has_stream true;
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  h_persist_raise 0;
  let o4 = h_execute "ses_x4" "auto" None None false false in
  h_outcome o4;
  h_dump ();
  reset ();
  h_sub "persist-settle";
  let _s5 = h_base_session "ses_x5" in
  h_has_stream true;
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  h_persist_raise 1;
  let o5 = h_execute "ses_x5" "auto" None None false false in
  h_outcome o5;
  h_dump ();
  reset ();
  h_sub "publish-failed";
  let _s6 = h_base_session "ses_x6" in
  h_has_stream true;
  h_stream_err (h_perr_simple "auth" "bad key" false) None;
  h_publish_raise 1;
  let o6 = h_execute "ses_x6" "auto" None None false false in
  h_outcome o6;
  h_dump ();
  reset ();
  h_sub "delta-publish";
  let _s7 = h_base_session "ses_x7" in
  h_has_stream true;
  let deltas7 = ref [] in
  h_strs_push deltas7 "## Objective\n";
  h_strs_push deltas7 "Did ";
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas7;
  h_publish_raise 1;
  let o7 = h_execute "ses_x7" "auto" None None false false in
  h_outcome o7;
  h_dump ();
  reset ();
  h_sub "bg-raise";
  let _s8 = h_idle_session "ses_x8" 250000 5000 in
  h_has_stream true;
  h_stream_raise "bg boom" None;
  h_precompute "ses_x8" None None;
  wait_held "ses_x8";
  h_dump ()

let sc_41_msg_shapes () =
  h_begin "msg_shapes";
  h_sub "shapes";
  let s = h_sess "ses_shp" in
  h_model "prov" "m1" None 10000 0 1000 false None (Some "cred1");
  h_sess_table "ses_shp" (Some (h_model_ref "prov" "m1" None));
  h_settings true 15 true;
  h_now 100000;
  let sys1 = h_msg s "sys1" "system" 1000 in
  h_mtext s sys1 "sys text";
  let syn1 = h_msg s "syn1" "synthetic" 1100 in
  h_mtext s syn1 "syn text";
  let sk1 = h_msg s "sk1" "skill" 1200 in
  h_mskill s sk1 "git";
  h_mtext s sk1 "skill body";
  let sh1 = h_msg s "sh1" "shell" 1300 in
  h_mcommand s sh1 "ls" "file1" true;
  let sh2 = h_msg s "sh2" "shell" 1400 in
  h_mcommand s sh2 "bgcmd" "x" true;
  let bgmeta = ref [] in
  h_fbool bgmeta "background" true;
  h_mmeta s sh2 bgmeta;
  let loc1 = h_msg s "loc1" "location-switched" 1500 in
  h_mdir s loc1 "/tmp/x";
  let ag1 = h_msg s "ag1" "agent-selected" 1600 in
  h_magent s ag1 "coder";
  let md1 = h_msg s "md1" "model-selected" 1700 in
  h_mmodel s md1 "prov" "m2" None;
  let id1 = h_msg s "id1" "idle" 1800 in
  h_mtext s id1 "done";
  let u1 = h_msg s "u1" "user" 1900 in
  h_mtext s u1 "hello user";
  let a1 = h_msg s "a1" "assistant" 2000 in
  h_mtext s a1 "ok";
  h_magent s a1 "build";
  h_mmodel s a1 "prov" "m1" None;
  h_mtokens s a1 9000 100 0 0 0;
  let u2 = h_msg s "u2" "user" 3000 in
  h_mtext s u2 ("u2 " ^ h_repeat "b" 37);
  h_has_stream true;
  let deltas = ref [] in
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let o1 = h_execute "ses_shp" "manual" None None false false in
  h_outcome o1;
  h_sub "second";
  h_stream_ok (h_summary_text ()) (Some (h_recorded 21 8 0 0 0 0.5)) deltas;
  let o2 = h_execute "ses_shp" "manual" None None false false in
  h_outcome o2;
  h_dump ();
  reset ();
  h_sub "text-script-override";
  let _s2 = h_base_session "ses_shp2" in
  h_text_script "u4" "[Custom]: u4 override";
  h_has_stream true;
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let o3 = h_execute "ses_shp2" "auto" None None false false in
  h_outcome o3;
  h_stream_ok (h_summary_text ()) (Some (h_recorded 21 8 0 0 0 0.5)) deltas;
  let o4 = h_execute "ses_shp2" "manual" None None false false in
  h_outcome o4;
  h_dump ()

let sc_42_window_native () =
  h_begin "window_native";
  h_sub "native-window";
  let s1 = h_sess "ses_nw1" in
  h_sess_model s1 "prov" "n1" None;
  h_model "prov" "n1" None 10000 0 1000 true None (Some "credN");
  h_sess_table "ses_nw1" (Some (h_model_ref "prov" "n1" None));
  h_settings true 15 true;
  h_now 100000;
  let u0 = h_msg s1 "u0" "user" 500 in
  h_mtext s1 u0 "old";
  let c0 = h_msg s1 "c0" "compaction" 600 in
  let nitems = ref [] in
  let nf = ref [] in
  h_ftext nf "type" "native";
  h_ftext nf "data" "x";
  h_jobj nitems nf;
  h_mstatus_completed s1 c0 "prov" "n1" None (Some "credN") "prev native" None None (Some !nitems);
  let cmeta = ref [] in
  h_ftext cmeta "keepID" "u0";
  h_mmeta s1 c0 cmeta;
  let u1 = h_msg s1 "u1" "user" 1000 in
  h_mtext s1 u1 ("u1 " ^ h_repeat "a" 37);
  let a1 = h_msg s1 "a1" "assistant" 2000 in
  h_mtext s1 a1 "ok";
  h_magent s1 a1 "build";
  h_mmodel s1 a1 "prov" "n1" None;
  h_mtokens s1 a1 9000 100 0 0 0;
  let u2 = h_msg s1 "u2" "user" 3000 in
  h_mtext s1 u2 ("u2 " ^ h_repeat "b" 37);
  let u3 = h_msg s1 "u3" "user" 4000 in
  h_mtext s1 u3 ("u3 " ^ h_repeat "c" 37);
  let u4 = h_msg s1 "u4" "user" 5000 in
  h_mtext s1 u4 ("u4 " ^ h_repeat "d" 37);
  h_native_est "c0" 100 100;
  h_est "u0" 100 100;
  h_est "u1" 100 100;
  h_est "a1" 100 100;
  h_est "u2" 100 100;
  h_est "u3" 100 100;
  h_est "u4" 100 100;
  ignore (h_native_window "c0");
  ignore (h_nw_msg "c0" "u9" "user" 600);
  h_nw_text "c0" "u9" "native hi";
  ignore (h_nw_msg "c0" "a9" "assistant" 700);
  h_nw_text "c0" "a9" "native reply";
  let outitems = ref [] in
  h_jtext outitems "nv-out";
  h_native_ok outitems (Some (h_recorded 50 10 0 0 0 0.3));
  let o1 = h_execute "ses_nw1" "auto" None None false false in
  h_outcome o1;
  h_dump ();
  reset ();
  h_sub "native-lists";
  let s2 = h_sess "ses_nw2" in
  h_sess_model s2 "prov" "n1" None;
  h_model "prov" "n1" None 10000 0 1000 true None (Some "credN");
  h_sess_table "ses_nw2" (Some (h_model_ref "prov" "n1" None));
  h_settings true 15 true;
  h_now 100000;
  let w0 = h_msg s2 "u0" "user" 500 in
  h_mtext s2 w0 "old";
  let wc0 = h_msg s2 "c0" "compaction" 600 in
  let witems = ref [] in
  h_jtext witems "nv-in";
  h_mstatus_completed s2 wc0 "prov" "n1" None (Some "credN") "prev native" None None (Some !witems);
  let bgitems = ref [] in
  let bgf = ref [] in
  h_ftext bgf "kind" "shell";
  h_ftext bgf "sessionID" "ses_nw2";
  h_ftext bgf "command" "make";
  h_jobj bgitems bgf;
  let subitems = ref [] in
  let subf = ref [] in
  h_ftext subf "id" "ses_kid";
  h_ftext subf "agent" "coder";
  h_ftext subf "title" "Kid";
  h_ftext subf "status" "idle";
  h_jobj subitems subf;
  let wmeta = ref [] in
  h_ftext wmeta "keepID" "u0";
  h_farr wmeta "background" bgitems;
  h_farr wmeta "subagents" subitems;
  h_mmeta s2 wc0 wmeta;
  let w1 = h_msg s2 "u1" "user" 1000 in
  h_mtext s2 w1 ("u1 " ^ h_repeat "a" 37);
  let wa1 = h_msg s2 "a1" "assistant" 2000 in
  h_mtext s2 wa1 "ok";
  h_mmodel s2 wa1 "prov" "n1" None;
  h_mtokens s2 wa1 9000 100 0 0 0;
  let w2 = h_msg s2 "u2" "user" 3000 in
  h_mtext s2 w2 ("u2 " ^ h_repeat "b" 37);
  let w3 = h_msg s2 "u3" "user" 4000 in
  h_mtext s2 w3 ("u3 " ^ h_repeat "c" 37);
  let w4 = h_msg s2 "u4" "user" 5000 in
  h_mtext s2 w4 ("u4 " ^ h_repeat "d" 37);
  h_native_est "c0" 100 100;
  h_est "u0" 100 100;
  h_est "u1" 100 100;
  h_est "a1" 100 100;
  h_est "u2" 100 100;
  h_est "u3" 100 100;
  h_est "u4" 100 100;
  ignore (h_native_window "c0");
  ignore (h_nw_msg "c0" "u9" "user" 600);
  h_nw_text "c0" "u9" "native hi";
  let wout = ref [] in
  h_jtext wout "nv-out2";
  h_native_ok wout (Some (h_recorded 50 10 0 0 0 0.3));
  let o2 = h_execute "ses_nw2" "auto" None None false false in
  h_outcome o2;
  h_dump ()

let sc_43_jobs_bgset () =
  h_begin "jobs_bgset";
  h_sub "bgset-lists";
  let _s1 = h_base_session "ses_j1" in
  h_jobs true;
  let bg1 = ref [] in
  h_ftext bg1 "kind" "shell";
  h_ftext bg1 "sessionID" "ses_j1";
  h_ftext bg1 "command" "cmd1";
  h_bg bg1;
  let set0 = h_bg_set_new () in
  let bg2 = ref [] in
  h_ftext bg2 "kind" "shell";
  h_ftext bg2 "sessionID" "ses_j1";
  h_ftext bg2 "command" "cmd2";
  h_bg_set_push set0 bg2;
  h_has_stream true;
  let deltas = ref [] in
  h_stream_ok_x (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas 0 0 (-1) set0;
  let o1 = h_execute "ses_j1" "auto" None None true false in
  h_outcome o1;
  h_dump ();
  reset ();
  h_sub "run-trigger-collect";
  let _s2 = h_base_session "ses_j2" in
  h_jobs true;
  let bg3 = ref [] in
  h_ftext bg3 "kind" "shell";
  h_ftext bg3 "sessionID" "ses_j2";
  h_ftext bg3 "command" "cmd1";
  h_bg bg3;
  let kid = h_sess "ses_kid" in
  h_sess_parent kid "ses_j2";
  h_sess_title kid "Kid";
  h_sess_times kid 100 None None None;
  h_has_stream true;
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let o2 = h_run_trigger "ses_j2" "auto" in
  h_outcome o2;
  h_dump ()

let sc_44_wake_exn () =
  h_begin "wake_exn";
  h_sub "delivered-publish-raise";
  let _s1 = h_base_session "ses_we1" in
  h_has_stream true;
  let deltas = ref [] in
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  h_publish_raise 0;
  let adm1 = h_compact "ses_we1" None "steer" in
  h_admission adm1;
  h_dump ();
  reset ();
  h_sub "started-publish-raise-in-drain";
  let _s2 = h_base_session "ses_we2" in
  h_has_stream true;
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  h_publish_raise 1;
  let adm2 = h_compact "ses_we2" None "steer" in
  h_admission adm2;
  h_dump ()

let sc_45_drain_exn () =
  h_begin "drain_exn";
  h_sub "exec-raise-failed-publish";
  let _s1 = h_base_session "ses_de1" in
  h_has_stream true;
  h_stream_raise "drain boom" None;
  let adm1 = h_compact "ses_de1" None "steer" in
  h_admission adm1;
  h_dump ();
  reset ();
  h_sub "failed-publish-raises";
  let _s2 = h_base_session "ses_de2" in
  h_has_stream true;
  h_stream_raise "drain boom" None;
  h_publish_raise 2;
  let adm2 = h_compact "ses_de2" None "steer" in
  h_admission adm2;
  h_dump ()


let sc_35_idle_anchor_guards () =
  h_begin "idle_anchor_guards";
  h_sub "outstanding-own";
  let _s1 = h_timer_session "ses_a1" in
  let bg1 = ref [] in
  h_ftext bg1 "kind" "subagent";
  h_ftext bg1 "sessionID" "ses_a1";
  h_ftext bg1 "childSessionID" "ses_kid";
  h_bg bg1;
  h_precompute "ses_a1" None (Some (-1519900, Some "30m"));
  h_dump ();
  reset ();
  h_sub "outstanding-descendant";
  let _s2 = h_timer_session "ses_a2" in
  let kid2 = h_sess "ses_kid" in
  h_sess_parent kid2 "ses_a2";
  let bg2 = ref [] in
  h_ftext bg2 "kind" "shell";
  h_ftext bg2 "sessionID" "ses_kid";
  h_ftext bg2 "command" "make";
  h_bg bg2;
  h_precompute "ses_a2" None (Some (-1519900, Some "30m"));
  h_dump ();
  reset ();
  h_sub "outstanding-other";
  let _s3 = h_timer_session "ses_a3" in
  let bg3 = ref [] in
  h_ftext bg3 "kind" "shell";
  h_ftext bg3 "sessionID" "ses_other";
  h_ftext bg3 "command" "make";
  h_bg bg3;
  h_has_stream true;
  let deltas3 = ref [] in
  h_stream_ok (h_summary_text ()) (Some (h_recorded 11 4 0 0 0 0.2)) deltas3;
  h_precompute "ses_a3" None (Some (-1519900, Some "30m"));
  h_dump ();
  h_wait_timer "ses_a3";
  h_dump ();
  reset ();
  h_sub "child-session";
  let _root4 = h_sess "ses_root4" in
  let s4 = h_timer_session "ses_a4" in
  h_sess_parent s4 "ses_root4";
  h_precompute "ses_a4" None (Some (-1519900, Some "30m"));
  h_dump ();
  reset ();
  h_sub "prompt-tokens-low";
  let s5 = h_sess "ses_a5" in
  h_sess_model s5 "prov" "m1" None;
  h_model "prov" "m1" None 300000 0 1000 false None (Some "cred1");
  h_sess_table "ses_a5" (Some (h_model_ref "prov" "m1" None));
  h_settings true 15 true;
  h_idle_flag true;
  h_now 100000;
  let a5u1 = h_msg s5 "u1" "user" 80000 in
  h_mtext s5 a5u1 ("u1 " ^ h_repeat "a" 37);
  let a5a1 = h_msg s5 "a1" "assistant" 90000 in
  h_mtext s5 a5a1 "ok";
  h_mmodel s5 a5a1 "prov" "m1" None;
  h_mtokens s5 a5a1 150000 100 0 0 0;
  let a5u2 = h_msg s5 "u2" "user" 95000 in
  h_mtext s5 a5u2 ("u2 " ^ h_repeat "b" 37);
  h_est "u1" 100 100;
  h_est "a1" 100 100;
  h_est "u2" 100 100;
  h_precompute "ses_a5" None (Some (-1519900, Some "30m"));
  h_dump ();
  reset ();
  h_sub "variant-mismatch";
  let s6 = h_timer_session "ses_a6" in
  h_mmodel s6 "a1" "prov" "m1" (Some "v1");
  h_precompute "ses_a6" None (Some (-1519900, Some "30m"));
  h_dump ();
  reset ();
  h_sub "idle-flag-off";
  let _s7 = h_timer_session "ses_a7" in
  h_idle_flag false;
  h_precompute "ses_a7" None (Some (-1519900, Some "30m"));
  h_dump ()

let sc_36_due_boundary () =
  h_begin "due_boundary";
  h_sub "exact";
  let _s1 = h_idle_session "ses_b1" 250000 5000 in
  h_has_stream true;
  let deltas = ref [] in
  h_stream_ok (h_summary_text ()) (Some (h_recorded 11 4 0 0 0 0.2)) deltas;
  h_precompute "ses_b1" (Some 252500) None;
  wait_held "ses_b1";
  h_dump ();
  reset ();
  h_sub "below";
  let _s2 = h_idle_session "ses_b2" 250000 5000 in
  h_precompute "ses_b2" (Some 252499) None;
  h_dump ();
  reset ();
  h_sub "cycle-first";
  let s3 = h_sess "ses_b3" in
  h_sess_model s3 "prov" "m1" None;
  h_model "prov" "m1" None 300000 0 1000 false None (Some "cred1");
  h_sess_table "ses_b3" (Some (h_model_ref "prov" "m1" None));
  h_settings true 15 true;
  h_idle_flag true;
  h_now 100000;
  let b3u1 = h_msg s3 "u1" "user" 80000 in
  h_mtext s3 b3u1 ("u1 " ^ h_repeat "a" 37);
  let b3a1 = h_msg s3 "a1" "assistant" 90000 in
  h_mtext s3 b3a1 "ok";
  h_mmodel s3 b3a1 "prov" "m1" None;
  h_mtokens s3 b3a1 210000 100 0 0 0;
  let b3a2 = h_msg s3 "a2" "assistant" 92000 in
  h_mtext s3 b3a2 "ok2";
  h_mmodel s3 b3a2 "prov" "m1" None;
  h_mtokens s3 b3a2 235000 100 0 0 0;
  let b3u3 = h_msg s3 "u3" "user" 95000 in
  h_mtext s3 b3u3 ("u3 " ^ h_repeat "c" 37);
  h_est "u1" 100 100;
  h_est "a1" 100 100;
  h_est "a2" 100 100;
  h_est "u3" 5000 5000;
  h_has_stream true;
  h_stream_ok (h_summary_text ()) (Some (h_recorded 11 4 0 0 0 0.2)) deltas;
  h_precompute "ses_b3" None None;
  wait_held "ses_b3";
  h_dump ();
  reset ();
  h_sub "keep-fits-window-update";
  let _s4 = h_idle_session "ses_b4" 250000 5000 in
  h_has_stream true;
  h_stream_ok (h_summary_text ()) (Some (h_recorded 11 4 0 0 0 0.2)) deltas;
  h_precompute "ses_b4" None None;
  wait_held "ses_b4";
  h_precompute "ses_b4" None (Some (-1519900, Some "30m"));
  wait_held "ses_b4";
  h_dump ()

let h_ms_session sid sess_model table_model a1_model a1_input =
  let s = h_sess sid in
  (match sess_model with
   | Some (p, i, n, c) ->
       h_sess_model s p i None;
       h_model p i None 10000 0 1000 n None (Some c)
   | None -> ());
  (match table_model with
   | Some (p, i, ctx, outp, n, c) ->
       h_model p i None ctx 0 outp n None (Some c);
       h_sess_table sid (Some (h_model_ref p i None))
   | None -> ());
  h_settings true 15 true;
  h_now 100000;
  let u1 = h_msg s "u1" "user" 1000 in
  h_mtext s u1 ("u1 " ^ h_repeat "a" 37);
  let a1 = h_msg s "a1" "assistant" 2000 in
  h_mtext s a1 "ok";
  h_mmodel s a1 (fst a1_model) (snd a1_model) None;
  h_mtokens s a1 a1_input 100 0 0 0;
  let u2 = h_msg s "u2" "user" 3000 in
  h_mtext s u2 ("u2 " ^ h_repeat "b" 37);
  let u3 = h_msg s "u3" "user" 4000 in
  h_mtext s u3 ("u3 " ^ h_repeat "c" 37);
  let u4 = h_msg s "u4" "user" 5000 in
  h_mtext s u4 ("u4 " ^ h_repeat "d" 37);
  h_est "u1" 100 100;
  h_est "a1" 100 100;
  h_est "u2" 100 100;
  h_est "u3" 100 100;
  h_est "u4" 100 100;
  s

let sc_37_model_select () =
  h_begin "model_select";
  h_sub "sess-model-only";
  let _s1 =
    h_ms_session "ses_ms1" (Some ("prov", "m1", false, "cred1")) None
      ("prov", "m1") 9000
  in
  h_has_stream true;
  let deltas = ref [] in
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let o1 = h_execute "ses_ms1" "auto" None None false false in
  h_outcome o1;
  h_dump ();
  reset ();
  h_sub "model-of-wins";
  let s2 = h_sess "ses_ms2" in
  h_sess_model s2 "prov" "m1" None;
  h_model "prov" "m1" None 10000 0 1000 false None (Some "cred1");
  h_model "prov" "m2" None 20000 0 500 false None (Some "cred2");
  h_sess_table "ses_ms2" (Some (h_model_ref "prov" "m2" None));
  h_settings true 15 true;
  h_now 100000;
  let m2u1 = h_msg s2 "u1" "user" 1000 in
  h_mtext s2 m2u1 ("u1 " ^ h_repeat "a" 37);
  let m2a1 = h_msg s2 "a1" "assistant" 2000 in
  h_mtext s2 m2a1 "ok";
  h_mmodel s2 m2a1 "prov" "m2" None;
  h_mtokens s2 m2a1 19000 100 0 0 0;
  let m2u2 = h_msg s2 "u2" "user" 3000 in
  h_mtext s2 m2u2 ("u2 " ^ h_repeat "b" 37);
  let m2u3 = h_msg s2 "u3" "user" 4000 in
  h_mtext s2 m2u3 ("u3 " ^ h_repeat "c" 37);
  let m2u4 = h_msg s2 "u4" "user" 5000 in
  h_mtext s2 m2u4 ("u4 " ^ h_repeat "d" 37);
  h_est "u1" 100 100;
  h_est "a1" 100 100;
  h_est "u2" 100 100;
  h_est "u3" 100 100;
  h_est "u4" 100 100;
  h_has_stream true;
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let o2 = h_execute "ses_ms2" "auto" None None false false in
  h_outcome o2;
  h_dump ();
  reset ();
  h_sub "no-model";
  let s3 = h_sess "ses_ms3" in
  h_settings true 15 true;
  h_now 100000;
  let m3u1 = h_msg s3 "u1" "user" 1000 in
  h_mtext s3 m3u1 ("u1 " ^ h_repeat "a" 37);
  let m3u2 = h_msg s3 "u2" "user" 2000 in
  h_mtext s3 m3u2 ("u2 " ^ h_repeat "b" 37);
  h_est "u1" 100 100;
  h_est "u2" 100 100;
  h_has_stream true;
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let o3 = h_execute "ses_ms3" "manual" None None false false in
  h_outcome o3;
  h_dump ();
  reset ();
  h_sub "native-sess-wins";
  let s4 = h_sess "ses_ms4" in
  h_sess_model s4 "prov" "n1" None;
  h_model "prov" "n1" None 10000 0 1000 true None (Some "credN");
  h_model "prov" "m1" None 10000 0 1000 false None (Some "cred1");
  h_sess_table "ses_ms4" (Some (h_model_ref "prov" "m1" None));
  h_settings true 15 true;
  h_now 100000;
  let m4u1 = h_msg s4 "u1" "user" 1000 in
  h_mtext s4 m4u1 ("u1 " ^ h_repeat "a" 37);
  let m4a1 = h_msg s4 "a1" "assistant" 2000 in
  h_mtext s4 m4a1 "ok";
  h_mmodel s4 m4a1 "prov" "n1" None;
  h_mtokens s4 m4a1 9000 100 0 0 0;
  let m4u2 = h_msg s4 "u2" "user" 3000 in
  h_mtext s4 m4u2 ("u2 " ^ h_repeat "b" 37);
  let m4u3 = h_msg s4 "u3" "user" 4000 in
  h_mtext s4 m4u3 ("u3 " ^ h_repeat "c" 37);
  let m4u4 = h_msg s4 "u4" "user" 5000 in
  h_mtext s4 m4u4 ("u4 " ^ h_repeat "d" 37);
  h_est "u1" 100 100;
  h_est "a1" 100 100;
  h_est "u2" 100 100;
  h_est "u3" 100 100;
  h_est "u4" 100 100;
  let nitems = ref [] in
  h_jtext nitems "nv-ms4";
  h_native_ok nitems (Some (h_recorded 50 10 0 0 0 0.3));
  let o4 = h_execute "ses_ms4" "auto" None None false false in
  h_outcome o4;
  h_dump ();
  reset ();
  h_sub "input-id-user-msg";
  let _s5 = h_base_session "ses_ms5" in
  h_has_stream true;
  h_stream_ok (h_summary_text ()) (Some (h_recorded 20 7 0 0 0 0.25)) deltas;
  let o5 = h_execute "ses_ms5" "manual" (Some "u2") None false false in
  h_outcome o5;
  h_dump ()

let sc_38_held_usage_order () =
  h_begin "held_usage_order";
  let _s = h_idle_session "ses_uo" 250000 5000 in
  h_has_stream true;
  let deltas = ref [] in
  h_hook (Some 100);
  h_stream_err (h_perr_simple "internal" "boom" true)
    (Some (h_recorded 1 0 0 0 0 0.1));
  h_stream_ok "not a summary" (Some (h_recorded 2 0 0 0 0 0.2)) deltas;
  h_stream_ok (h_summary_text ()) (Some (h_recorded 3 0 0 0 0 0.3)) deltas;
  h_precompute "ses_uo" None None;
  wait_held "ses_uo";
  h_dump ();
  let o = h_run_trigger "ses_uo" "auto" in
  h_outcome o;
  h_dump ()

let () =
  sc_01a_helpers_pure ();
  sc_01b_plan_fp_held ();
  sc_01c_retry_classify ();
  sc_02_lists ();
  sc_02b_lists_cap ();
  sc_03_exec_missing ();
  sc_04_exec_nothing ();
  sc_05_exec_auto_ok ();
  sc_06_exec_nudge ();
  sc_07_exec_rejected_empty ();
  sc_08_exec_rejected_template ();
  sc_09_exec_error_norm ();
  sc_10_deliver_shrink ();
  sc_11_flatten_none ();
  sc_12_media_retry ();
  sc_13_native ();
  sc_14_held_execute ();
  sc_15_exec_variants ();
  sc_16_checkpoint ();
  sc_17_system_tools ();
  sc_20_compact_admit ();
  sc_21_compact_conflicts ();
  sc_22_drain_plans ();
  sc_23_wake_reenter ();
  sc_24_revert ();
  sc_25_run_trigger_held ();
  sc_30_precompute_due ();
  sc_31_split_none_failures ();
  sc_32_precompute_guards ();
  sc_33_idle_timer ();
  sc_34_resume ();
  sc_40_exceptions ();
  sc_41_msg_shapes ();
  sc_42_window_native ();
  sc_43_jobs_bgset ();
  sc_44_wake_exn ();
  sc_45_drain_exn ();
  sc_35_idle_anchor_guards ();
  sc_36_due_boundary ();
  sc_37_model_select ();
  sc_38_held_usage_order ()
