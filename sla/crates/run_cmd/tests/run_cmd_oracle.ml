(* Differential oracle for lib/run_cmd.ml. Mirrors
   run_cmd_harness.sla line for line: same scenarios against
   the real module (real Json/Mime/Model_ref/Session/
   Session_view/Turn; Message/Session_store/Session_deep/
   Sqlite_store/Message_json/Stream are the tests/oracle_*
   deterministic stubs). Sink chunks, outcomes, session
   dumps, transport requests and clock/id counters are
   rendered canonically; the SLA harness renders the same
   shapes from its model. *)

let lab label value = Printf.printf "%s%s\n%!" label value
let q s = Printf.sprintf "%S" s
let bool_s = string_of_bool
let opt_q = function None -> "-" | Some s -> q s
let opt_i64 = function None -> "-" | Some n -> Int64.to_string n
let opt_int = function None -> "-" | Some n -> string_of_int n
let hex64 f = Printf.sprintf "%016Lx" (Int64.bits_of_float f)
let opt_hex = function None -> "-" | Some f -> hex64 f

let rec canon_json = function
  | Message.Null -> "null"
  | Message.Bool b -> bool_s b
  | Message.Int n -> Printf.sprintf "int(%d)" n
  | Message.Float f -> Printf.sprintf "float(%s)" (hex64 f)
  | Message.String s -> Printf.sprintf "str(%s)" (q s)
  | Message.Array items ->
      "arr[" ^ String.concat "," (List.map canon_json items) ^ "]"
  | Message.Object fields -> "obj" ^ canon_fields fields

and canon_fields fields =
  "{"
  ^ String.concat ","
      (List.map (fun (k, v) -> q k ^ "=" ^ canon_json v) fields)
  ^ "}"

let opt_fields = function None -> "-" | Some fields -> canon_fields fields

let canon_error (e : Message.error) =
  Printf.sprintf "error(%s,%s,%s,%s)" (q e.type_) (q e.message)
    (opt_int e.status) (opt_int e.retryAfterMs)

let opt_error = function None -> "-" | Some e -> canon_error e

let canon_model (m : Message.model_ref) =
  Printf.sprintf "model(%s,%s,%s)" (q m.id) (q m.providerID)
    (opt_q m.variant)

let opt_model = function None -> "-" | Some m -> canon_model m

let canon_tokens (t : Message.tokens) =
  Printf.sprintf "(%s,%s,%s,%s,%s)" (hex64 t.input) (hex64 t.output)
    (hex64 t.reasoning) (hex64 t.cache_read) (hex64 t.cache_write)

let canon_tool_content = function
  | Message.ToolText { text } -> Printf.sprintf "text(%s)" (q text)
  | Message.ToolFile { uri; mime; name } ->
      Printf.sprintf "file(%s,%s,%s)" (q uri) (q mime) (opt_q name)

let canon_tool_contents items =
  "[" ^ String.concat "," (List.map canon_tool_content items) ^ "]"

let canon_content = function
  | Message.Text { text; native } ->
      Printf.sprintf "text(%s,%s)" (q text) (opt_fields native)
  | Message.Reasoning { text; native; time_created; time_completed } ->
      Printf.sprintf "reasoning(%s,%s,%s,%s)" (q text) (opt_fields native)
        (opt_i64 time_created) (opt_i64 time_completed)
  | Message.Compaction_part { provider; id; encrypted; text } ->
      Printf.sprintf "compaction(%s,%s,%s,%s)" (q provider) (opt_q id)
        (opt_q encrypted) (opt_q text)
  | Message.Tool
      { id; name; executed; native; state; time_created; time_ran;
        time_completed } ->
      let state_text =
        match state with
        | Message.Streaming { input } ->
            Printf.sprintf "streaming(%s)" (q input)
        | Message.Running { input; metadata; data } ->
            Printf.sprintf "running(%s,%s,%s)" (canon_fields input)
              (canon_fields metadata)
              (match data with None -> "-" | Some v -> canon_json v)
        | Message.Completed { input; content; metadata } ->
            Printf.sprintf "completed(%s,%s,%s)" (canon_fields input)
              (canon_tool_contents content) (opt_fields metadata)
        | Message.Error { input; error; content; metadata } ->
            Printf.sprintf "error(%s,%s,%s,%s)" (canon_fields input)
              (canon_error error)
              (match content with
               | None -> "-"
               | Some items -> canon_tool_contents items)
              (opt_fields metadata)
      in
      Printf.sprintf "tool(%s,%s,%s,%s,%s,%Ld,%s,%s)" (q id) (q name)
        (match executed with None -> "-" | Some b -> bool_s b)
        (opt_fields native) state_text time_created (opt_i64 time_ran)
        (opt_i64 time_completed)

let canon_contents items =
  "[" ^ String.concat "," (List.map canon_content items) ^ "]"

let opt_json_list = function
  | None -> "-"
  | Some items -> "[" ^ String.concat "," (List.map canon_json items) ^ "]"

let payload_of_message = function
  | Message.User m ->
      Printf.sprintf "files=%s agents=%s skills=%s"
        (opt_json_list m.files) (opt_json_list m.agents)
        (opt_json_list m.skills)
  | Message.Assistant m ->
      let snapshot =
        match m.snapshot with
        | None -> "-"
        | Some s ->
            Printf.sprintf "(%s,%s,%s)" (opt_q s.start) (opt_q s.end_)
              (match s.files with
               | None -> "-"
               | Some files ->
                   "[" ^ String.concat "," (List.map q files) ^ "]")
      in
      let retry =
        match m.retry with
        | None -> "-"
        | Some r ->
            Printf.sprintf "(%d,%Ld,%s)" r.attempt r.at
              (canon_error r.error)
      in
      Printf.sprintf
        "credential=%s snapshot=%s rawFinish=%s native=%s retry=%s content=%s"
        (opt_q m.credentialID) snapshot (opt_q m.rawFinish)
        (opt_fields m.native) retry (canon_contents m.content)
  | Message.System m -> Printf.sprintf "description=%s" (opt_q m.description)
  | Message.Synthetic m ->
      Printf.sprintf "description=%s" (opt_q m.description)
  | Message.AgentSelected _ | Message.ModelSelected _ | Message.Idle _ -> ""
  | Message.Compaction m ->
      let status =
        match m.status with
        | Message.Compaction_running { summary } ->
            Printf.sprintf "running(%s)" (q summary)
        | Message.Compaction_completed c ->
            Printf.sprintf "completed(%s,%s,%s,%s,%s,%s,%s)"
              (opt_model c.model) (opt_q c.credentialID)
              (opt_json_list c.native_messages) (canon_fields c.native_extra)
              (q c.summary) (opt_hex c.cost)
              (match c.tokens with
               | None -> "-"
               | Some t -> canon_tokens t)
        | Message.Compaction_failed f ->
            Printf.sprintf "failed(%s,%s,%s)" (canon_error f.error)
              (opt_hex f.cost)
              (match f.tokens with
               | None -> "-"
               | Some t -> canon_tokens t)
      in
      Printf.sprintf "reason=%s status=%s" (q m.reason) status
  | Message.LocationSwitched m ->
      let location (l : Message.location_ref) =
        Printf.sprintf "(%s,%s)" (q l.directory) (opt_q l.workspaceID)
      in
      Printf.sprintf "location=%s project=%s subpath=%s previous=%s"
        (location m.location) (opt_q m.projectID) (opt_q m.subpath)
        (match m.previous with
         | None -> "-"
         | Some (l, p, s) ->
             Printf.sprintf "(%s,%s,%s)" (location l) (opt_q p) (opt_q s))
  | Message.Skill m -> Printf.sprintf "skill=%s name=%s" (q m.skill) (q m.name)
  | Message.Shell m ->
      Printf.sprintf "shellID=%s command=%s status=%s exit=%s output=%s tcomp=%s"
        (q m.shellID) (q m.command) (q m.status) (opt_hex m.exit)
        (match m.output with
         | None -> "-"
         | Some o ->
             Printf.sprintf "(%s,%d,%d,%s)" (q o.output) o.cursor o.size
               (bool_s o.truncated))
        (opt_i64 m.time_completed)

let render_message message =
  let base = Message.base_of message in
  let text, agent, prev_agent, model, prev_model, finish, cost, tokens,
      error, outcome, tcomp =
    match message with
    | Message.User m -> (m.text, "", None, None, None, None, None, None, None, None, None)
    | Message.Assistant m ->
        ( "", m.agent, None, Some m.model, None, m.finish, m.cost, m.tokens,
          m.error, None, m.time_completed )
    | Message.System m -> (m.text, "", None, None, None, None, None, None, None, None, None)
    | Message.Synthetic m ->
        (m.text, "", None, None, None, None, None, None, None, None, None)
    | Message.AgentSelected m ->
        ("", m.agent, m.previous, None, None, None, None, None, None, None, None)
    | Message.ModelSelected m ->
        ("", "", None, Some m.model, m.previous, None, None, None, None, None, None)
    | Message.Idle m ->
        ("", "", None, None, None, None, None, None, m.error, Some m.outcome, None)
    | Message.Compaction _ | Message.LocationSwitched _ ->
        ("", "", None, None, None, None, None, None, None, None, None)
    | Message.Skill m -> (m.text, "", None, None, None, None, None, None, None, None, None)
    | Message.Shell _ -> ("", "", None, None, None, None, None, None, None, None, None)
  in
  Printf.sprintf
    "MSG %s id=%s created=%Ld meta=%s text=%s agent=%s prev_agent=%s model=%s prev_model=%s finish=%s cost=%s tokens=%s error=%s outcome=%s tcomp=%s payload=%s"
    (Message.type_name message) base.id base.time_created
    (opt_fields base.metadata) (q text) (q agent) (opt_q prev_agent)
    (match model with
     | None -> canon_model { Message.id = ""; providerID = ""; variant = None }
     | Some m -> canon_model m)
    (opt_model prev_model) (opt_q finish) (opt_hex cost)
    (match tokens with None -> "-" | Some t -> canon_tokens t)
    (opt_error error) (opt_q outcome) (opt_i64 tcomp)
    (q (payload_of_message message))

let render_session (s : Session.t) =
  lab "SESS "
    (Printf.sprintf
       "id=%s parent=%s fork=%s project=%s agent=%s model=%s cost=%s tokens=%d,%d,%d,%d,%d outcome=%s title=%s dir=%s ws=%s subpath=%s meta=%s perm=%s revert=%s created=%Ld updated=%Ld busy=%s idle=%s viewed=%s archived=%s msgs=%d"
       s.id (opt_q s.parentID)
       (match s.fork with
        | None -> "-"
        | Some f ->
            Printf.sprintf "(%s,%s,%s)" (q f.sessionID) (q f.boundary_type)
              (q f.boundary_messageID))
       (q s.projectID) (opt_q s.agent) (opt_model s.model) (hex64 s.cost)
       s.tokens.input s.tokens.output s.tokens.reasoning
       s.tokens.cache_read s.tokens.cache_write (opt_q s.outcome)
       (opt_q s.title) (q s.location.directory)
       (opt_q s.location.workspaceID) (opt_q s.subpath)
       (match s.metadata with
        | None -> "-"
        | Some fields -> q (Json.to_string (Json.Object fields)))
       (match s.permissions with
        | None -> "-"
        | Some v -> q (Json.to_string v))
       (match s.revert with
        | None -> "-"
        | Some r -> q (Json.to_string (Session.revert_json r)))
       s.time_created s.time_updated (opt_i64 s.time_busy)
       (opt_i64 s.time_idle) (opt_i64 s.time_viewed)
       (opt_i64 s.time_archived)
       (List.length s.messages_rev));
  List.iter (fun m -> lab "" (render_message m)) (Session.history s)

let dump_store store = List.iter render_session store.Session_store.sessions

let dump_clock () =
  lab "CLOCK "
    (Printf.sprintf "next=%Ld msg_seq=%d ses_seq=%d" !Message.clock
       !Message.msg_seq !Message.ses_seq)

let render_worktree = function
  | None -> "none"
  | Some Run_cmd.Unnamed -> "unnamed"
  | Some (Run_cmd.Named name) -> "named:" ^ q name

let render_options (o : Run_cmd.options) =
  Printf.sprintf
    "msg=[%s] cont=%s sess=%s fork=%s wt=%s model=%s agent=%s fmt=%s files=[%s] title=%s arch=%s think=%s auto=%s standalone=%s server=%s"
    (String.concat ";" (List.map q o.message))
    (bool_s o.continue_) (opt_q o.session) (bool_s o.fork)
    (render_worktree o.worktree) (opt_q o.model) (opt_q o.agent)
    (match o.format with Run_cmd.Default -> "default" | Run_cmd.Json -> "json")
    (String.concat ";" (List.map q o.files))
    (opt_q o.title) (bool_s o.archived) (bool_s o.thinking) (bool_s o.auto)
    (bool_s o.standalone) (opt_q o.server)

let render_outcome (o : Run_cmd.outcome) =
  Printf.sprintf
    "exit=%d sess=%s resume=%s forked=%s title=%s arch=%s wt=%s" o.exit_code
    (opt_q o.session_id) (bool_s o.resume) (opt_q o.forked_from)
    (opt_q o.title) (bool_s o.archived) (render_worktree o.worktree)

(* Sink / transport script *)
let stdout_chunks : string list ref = ref []
let stderr_chunks : string list ref = ref []
let stdout_printed = ref 0
let stderr_printed = ref 0

let drain_sink () =
  let rec go prefix chunks printed =
    match chunks with
    | [] -> ()
    | chunk :: rest ->
        if printed > 0 then go prefix rest (printed - 1)
        else (
          lab prefix (q chunk);
          go prefix rest 0)
  in
  go "OUT " !stdout_chunks !stdout_printed;
  stdout_printed := List.length !stdout_chunks;
  go "ERR " !stderr_chunks !stderr_printed;
  stderr_printed := List.length !stderr_chunks

let make_sink is_tty : Run_cmd.sink =
  {
    stdout = (fun s -> stdout_chunks := !stdout_chunks @ [ s ]);
    stderr = (fun s -> stderr_chunks := !stderr_chunks @ [ s ]);
    is_tty;
  }

let transport_events : Turn.event list ref = ref []
let transport_result : (unit, string) result ref = ref (Ok ())
let transport_structured : Message.error option ref = ref None
let transport_cancelled : bool option ref = ref None
let transport_calls : Run_cmd.request list ref = ref []
let agent_rules : (string * string) list ref = ref []

let transport (request : Run_cmd.request) on_event =
  transport_calls := !transport_calls @ [ request ];
  List.iter on_event !transport_events;
  (match !transport_structured with
   | Some error -> Run_cmd.set_structured_error (Some error)
   | None -> ());
  (match !transport_cancelled with
   | Some value -> Run_cmd.set_cancelled value
   | None -> ());
  !transport_result

let dump_calls () =
  List.iter
    (fun (r : Run_cmd.request) ->
      lab "REQ "
        (Printf.sprintf
           "sess=%s msg=%s files=[%s] agent=%s model=%s auto=%s think=%s fmt=%s"
           (q r.session_id) (q r.message)
           (String.concat ";"
              (List.map (fun (uri, name) -> Printf.sprintf "(%s,%s)" (q uri) (q name)) r.files))
           (q r.agent) (opt_model r.model) (bool_s r.auto)
           (bool_s r.thinking)
           (match r.format with
            | Run_cmd.Default -> "default"
            | Run_cmd.Json -> "json")))
    !transport_calls

let reset_all () =
  Message.reset ();
  Sqlite_store.reset ();
  Session_deep.reset ();
  stdout_chunks := [];
  stderr_chunks := [];
  stdout_printed := 0;
  stderr_printed := 0;
  transport_events := [];
  transport_result := Ok ();
  transport_structured := None;
  transport_cancelled := None;
  transport_calls := [];
  agent_rules := [];
  Run_cmd.set_structured_error None;
  Run_cmd.set_cancelled false

let validate_agent agent =
  match List.assoc_opt agent !agent_rules with
  | Some message -> Error message
  | None -> Ok ()

let run_execute label store options ?piped ?(directory = "/tmp/rc-work")
    ?(is_tty = false) () =
  let outcome =
    Run_cmd.execute ~store ~transport ~sink:(make_sink is_tty) ?piped
      ~directory ~validate_agent options
  in
  lab label (render_outcome outcome);
  drain_sink ();
  dump_calls ();
  transport_calls := [];
  dump_store store;
  dump_clock ()

let opts ?(message = [ "hello" ]) ?(continue_ = false) ?session
    ?(fork = false) ?worktree ?model ?agent ?(format = Run_cmd.Default)
    ?(files = []) ?title ?(archived = false) ?(thinking = false)
    ?(auto = false) ?(standalone = false) ?server () : Run_cmd.options =
  {
    message;
    continue_;
    session;
    fork;
    worktree;
    model;
    agent;
    format;
    files;
    title;
    archived;
    thinking;
    auto;
    standalone;
    server;
  }

(* ---------- section A: parse ---------- *)

let parse_case label args =
  match Run_cmd.parse args with
  | Ok options -> lab label ("ok " ^ render_options options)
  | Error message -> lab label ("err " ^ q message)

let section_a () =
  parse_case "parse_empty " [];
  parse_case "parse_msg " [ "hello"; "world" ];
  parse_case "parse_flags "
    [ "--continue"; "--session"; "ses_1"; "--fork"; "--model"; "p/m#v";
      "--agent"; "plan"; "--format"; "json"; "--file"; "a.txt"; "-f";
      "b.png"; "--title"; "T"; "--archived"; "--thinking"; "--auto";
      "hi" ];
  parse_case "parse_eq "
    [ "--session=ses_2"; "--model=p/m"; "--format=default"; "--title=";
      "--file=x"; "hi" ];
  parse_case "parse_short " [ "-c"; "-s"; "ses_3"; "-m"; "p/m"; "-f"; "a"; "hi" ];
  parse_case "parse_cluster " [ "-cf"; "a.txt"; "hi" ];
  parse_case "parse_cluster2 " [ "-cs"; "ses_4"; "hi" ];
  parse_case "parse_cluster_missing " [ "-sm"; "hi" ];
  parse_case "parse_cluster_unknown " [ "-cz"; "hi" ];
  parse_case "parse_hv " [ "-hv"; "--help"; "hi" ];
  parse_case "parse_worktree " [ "--worktree"; "hi" ];
  parse_case "parse_worktree_named " [ "--worktree=feat"; "hi" ];
  parse_case "parse_worktree_empty " [ "--worktree="; "hi" ];
  parse_case "parse_w_short " [ "-w"; "hi" ];
  parse_case "parse_w_cluster " [ "-cw"; "hi" ];
  parse_case "parse_bool_space " [ "--thinking"; "true" ];
  parse_case "parse_bool_space_false " [ "--thinking"; "false"; "hi" ];
  parse_case "parse_bool_eq " [ "--fork=yes"; "--archived=0"; "hi" ];
  parse_case "parse_bool_bad " [ "--thinking=maybe"; "hi" ];
  parse_case "parse_bool_empty " [ "--thinking="; "hi" ];
  parse_case "parse_no " [ "--no-thinking"; "--no-continue"; "hi" ];
  parse_case "parse_no_value " [ "--no-thinking=true"; "hi" ];
  parse_case "parse_no_space " [ "--no-thinking"; "true"; "hi" ];
  parse_case "parse_no_c " [ "--no-c"; "hi" ];
  parse_case "parse_aliases "
    [ "--c"; "--s"; "ses_5"; "--m"; "p/m"; "--f"; "a"; "--w"; "hi" ];
  parse_case "parse_auto_alias "
    [ "--yolo"; "--dangerously-skip-permissions=false"; "hi" ];
  parse_case "parse_auto_alias2 "
    [ "--auto=false"; "--yolo"; "hi" ];
  parse_case "parse_global_bool "
    [ "--standalone"; "--print-logs"; "--wizard=false"; "hi" ];
  parse_case "parse_dup " [ "--model"; "a/b"; "--model"; "c/d"; "hi" ];
  parse_case "parse_dup3 "
    [ "--model"; "a/b"; "--model"; "c/d"; "--model"; "e/f"; "hi" ];
  parse_case "parse_dup_bool " [ "-c"; "--continue"; "hi" ];
  parse_case "parse_dup_file " [ "-f"; "a"; "-f"; "b"; "hi" ];
  parse_case "parse_missing " [ "--model" ];
  parse_case "parse_missing_flaglike " [ "--model"; "--fork"; "hi" ];
  parse_case "parse_missing_dashdash " [ "--model"; "--"; "hi" ];
  parse_case "parse_value_dash " [ "--model"; "-"; "hi" ];
  parse_case "parse_value_negative " [ "--title"; "-5"; "hi" ];
  parse_case "parse_format_bad " [ "--format"; "yaml"; "hi" ];
  parse_case "parse_format_empty " [ "--format="; "hi" ];
  parse_case "parse_log_level " [ "--log-level"; "debug"; "hi" ];
  parse_case "parse_log_level_bad " [ "--log-level"; "loud"; "hi" ];
  parse_case "parse_log_level_empty " [ "--log-level="; "hi" ];
  parse_case "parse_completions " [ "--completions"; "zsh"; "hi" ];
  parse_case "parse_completions_bad " [ "--completions"; "tcsh"; "hi" ];
  parse_case "parse_server_ok "
    [ "--server"; "https://example.com:8443/path"; "hi" ];
  parse_case "parse_server_host " [ "--server"; "example.com"; "hi" ];
  parse_case "parse_server_ipv6 " [ "--server"; "[::1]:8080"; "hi" ];
  parse_case "parse_server_bad_scheme " [ "--server"; "ftp://x.com"; "hi" ];
  parse_case "parse_server_bad_cred "
    [ "--server"; "https://user@example.com"; "hi" ];
  parse_case "parse_server_bad_port " [ "--server"; "example.com:abc"; "hi" ];
  parse_case "parse_server_bad_space " [ "--server"; "exa mple.com"; "hi" ];
  parse_case "parse_server_empty " [ "--server="; "hi" ];
  parse_case "parse_server_underscore " [ "--server"; "my_host.local"; "hi" ];
  parse_case "parse_unknown " [ "--bogus"; "hi" ];
  parse_case "parse_unknown_near " [ "--modl"; "p/m"; "hi" ];
  parse_case "parse_unknown_near2 " [ "--contine"; "hi" ];
  parse_case "parse_unknown_short " [ "-z"; "hi" ];
  parse_case "parse_unknown_multi " [ "--bogus"; "--alsono"; "hi" ];
  parse_case "parse_terminator " [ "--"; "--fork"; "-c" ];
  parse_case "parse_negative " [ "-5"; "-3.14"; "-.5"; "-1e10"; "-2.5e-3" ];
  parse_case "parse_negative_bad " [ "-5x"; "hi" ];
  parse_case "parse_dash " [ "-"; "hi" ];
  parse_case "parse_empty_arg " [ ""; "hi" ];
  parse_case "parse_eq_message " [ "a=b"; "--=x"; "hi" ];
  parse_case "parse_bool_then_msg " [ "--thinking"; "yes"; "more" ];
  parse_case "parse_file_101 "
    (List.concat (List.init 101 (fun i -> [ "-f"; Printf.sprintf "f%d" i ]))
     @ [ "hi" ]);
  parse_case "parse_errors_and_validation "
    [ "--format"; "yaml"; "--bogus"; "hi" ];
  parse_case "parse_validation_first "
    [ "--format"; "yaml"; "--log-level"; "loud"; "hi" ]

(* ---------- section B: validate / message / files / json ---------- *)

let section_b () =
  let validate_case label options =
    match Run_cmd.validate options with
    | Ok () -> lab label "ok"
    | Error message -> lab label ("err " ^ q message)
  in
  validate_case "validate_ok " (opts ());
  validate_case "validate_server_standalone "
    (opts ~server:"example.com" ~standalone:true ());
  validate_case "validate_fork_alone " (opts ~fork:true ());
  validate_case "validate_fork_empty_session "
    (opts ~fork:true ~session:"" ());
  validate_case "validate_fork_continue " (opts ~fork:true ~continue_:true ());
  validate_case "validate_worktree_continue "
    (opts ~worktree:Run_cmd.Unnamed ~continue_:true ());
  validate_case "validate_worktree_session "
    (opts ~worktree:(Run_cmd.Named "x") ~session:"ses_1" ());
  validate_case "validate_worktree_empty_session "
    (opts ~worktree:Run_cmd.Unnamed ~session:"" ());
  let merge_case label message piped =
    lab label (opt_q (Run_cmd.merge_input message piped))
  in
  merge_case "merge_none_none " None None;
  merge_case "merge_none_empty " None (Some "");
  merge_case "merge_none_piped " None (Some "piped");
  merge_case "merge_msg_none " (Some "msg") None;
  merge_case "merge_both " (Some "msg") (Some "piped");
  merge_case "merge_both_empty_piped " (Some "msg") (Some "");
  let prepare_case label options piped =
    match Run_cmd.prepare_message options piped with
    | Ok message -> lab label ("ok " ^ q message)
    | Error message -> lab label ("err " ^ q message)
  in
  prepare_case "prepare_msg " (opts ~message:[ "a"; "b" ] ()) None;
  prepare_case "prepare_piped_only " (opts ~message:[] ()) (Some "piped");
  prepare_case "prepare_both " (opts ~message:[ "a" ] ()) (Some "piped");
  prepare_case "prepare_blank " (opts ~message:[ "  " ] ()) (Some "\n");
  prepare_case "prepare_none " (opts ~message:[] ()) None;
  prepare_case "prepare_trim_kept " (opts ~message:[ "  hi  " ] ()) None;
  let title_case label options resume message =
    lab label (opt_q (Run_cmd.title_update options ~resume ~message))
  in
  title_case "title_none " (opts ()) false "hello";
  title_case "title_given " (opts ~title:"T" ()) false "hello";
  title_case "title_resume " (opts ~title:"T" ()) true "hello";
  title_case "title_empty_short " (opts ~title:"" ()) false "hello";
  title_case "title_empty_long " (opts ~title:"" ()) false
    (String.make 60 'x');
  title_case "title_empty_exact " (opts ~title:"" ()) false
    (String.make 50 'y');
  let archived_case label options resume =
    lab label (bool_s (Run_cmd.archived_update options ~resume))
  in
  archived_case "archived_fresh " (opts ~archived:true ()) false;
  archived_case "archived_resume " (opts ~archived:true ()) true;
  archived_case "archived_fork " (opts ~archived:true ~fork:true ()) true;
  archived_case "archived_off " (opts ()) false;
  lab "base64_empty " (q (Run_cmd.base64_encode ""));
  lab "base64_f " (q (Run_cmd.base64_encode "f"));
  lab "base64_fo " (q (Run_cmd.base64_encode "fo"));
  lab "base64_foo " (q (Run_cmd.base64_encode "foo"));
  lab "base64_binary " (q (Run_cmd.base64_encode "\x00\xff\xfe\x01"));
  List.iter
    (fun name -> lab ("mime_" ^ name ^ " ") (q (Run_cmd.mime_of_name name)))
    [ "a.png"; "a.JPG"; "a.pdf"; "a.txt"; "a.md"; "a.csv"; "a.mp4";
      "a.unknown"; "noext"; "png"; ".hidden"; "a.tar.gz"; "a." ];
  lab "binary_empty " (bool_s (Run_cmd.is_binary_content ""));
  lab "binary_text " (bool_s (Run_cmd.is_binary_content "hello\nworld\t"));
  lab "binary_nul " (bool_s (Run_cmd.is_binary_content "a\x00b"));
  lab "binary_controls "
    (bool_s (Run_cmd.is_binary_content "\x01\x02\x03\x04abcd"));
  lab "binary_few_controls "
    (bool_s (Run_cmd.is_binary_content "\x01abcdefghij"));
  lab "utf8_ascii " (bool_s (Run_cmd.valid_utf8 "hello"));
  lab "utf8_2byte " (bool_s (Run_cmd.valid_utf8 "caf\xc3\xa9"));
  lab "utf8_3byte " (bool_s (Run_cmd.valid_utf8 "\xe2\x9c\x97"));
  lab "utf8_4byte " (bool_s (Run_cmd.valid_utf8 "\xf0\x9f\x98\x80"));
  lab "utf8_bad_cont " (bool_s (Run_cmd.valid_utf8 "\xc3\x28"));
  lab "utf8_truncated " (bool_s (Run_cmd.valid_utf8 "\xe2\x9c"));
  lab "utf8_overlong_lead " (bool_s (Run_cmd.valid_utf8 "\xc0\x80"));
  lab "utf8_ff " (bool_s (Run_cmd.valid_utf8 "\xff"));
  let json_case label value =
    lab label (q (Json.to_string (Run_cmd.json_of_message value)))
  in
  json_case "json_null " Message.Null;
  json_case "json_bool " (Message.Bool true);
  json_case "json_int " (Message.Int (-42));
  json_case "json_float_int " (Message.Float 3.0);
  json_case "json_float_frac " (Message.Float 0.1);
  json_case "json_float_big " (Message.Float 1e21);
  json_case "json_float_small " (Message.Float 1.5e-7);
  json_case "json_float_neg_zero " (Message.Float (-0.0));
  json_case "json_float_inf " (Message.Float infinity);
  json_case "json_float_nan " (Message.Float nan);
  json_case "json_string " (Message.String "a\"b\\c\nd\x01\xe2\x9c\x97");
  json_case "json_nested "
    (Message.Object
       [ ("a", Message.Array [ Message.Int 1; Message.Float 2.5 ]);
         ("b", Message.Object [ ("c", Message.String "x") ]) ]);
  (* report_error / structured / cancelled *)
  reset_all ();
  Run_cmd.report_error ~sink:(make_sink false) ~format:Run_cmd.Default
    "plain failure";
  Run_cmd.report_error ~sink:(make_sink false) ~format:Run_cmd.Default
    "Error: prefixed";
  Run_cmd.report_error ~sink:(make_sink false) ~format:Run_cmd.Json
    "json failure";
  Run_cmd.report_error ~sink:(make_sink false) ~format:Run_cmd.Json
    ~session_id:"ses_9" "with session";
  Run_cmd.report_error ~sink:(make_sink false) ~format:Run_cmd.Json
    ~session_id:"ses_9"
    ~error:
      { Message.type_ = "provider.rate-limit"; message = "slow down";
        status = Some 429; retryAfterMs = Some 1500 }
    "slow down";
  drain_sink ();
  dump_clock ();
  Run_cmd.set_structured_error
    (Some
       { Message.type_ = "provider.auth"; message = "nope";
         status = Some 401; retryAfterMs = None });
  lab "structured_take_match "
    (opt_error (Run_cmd.take_structured_error "nope"));
  Run_cmd.set_structured_error
    (Some
       { Message.type_ = "provider.auth"; message = "nope";
         status = None; retryAfterMs = None });
  lab "structured_take_mismatch "
    (opt_error (Run_cmd.take_structured_error "other"));
  lab "structured_take_empty "
    (opt_error (Run_cmd.take_structured_error "nope"));
  lab "cancelled_default " (bool_s (Run_cmd.is_cancelled ()));
  Run_cmd.set_cancelled true;
  lab "cancelled_set " (bool_s (Run_cmd.is_cancelled ()));
  Run_cmd.set_cancelled false;
  (* prepare_file over the real fixture tree *)
  let file_case label input =
    match Run_cmd.prepare_file ~directory:"/tmp/rc-work" input with
    | Ok (Run_cmd.Text_file text) -> lab label ("text " ^ q text)
    | Ok (Run_cmd.Attachment { uri; name }) ->
        lab label (Printf.sprintf "attach uri=%s name=%s" (q uri) (q name))
    | Error message -> lab label ("err " ^ q message)
  in
  file_case "file_text " "note.txt";
  file_case "file_json_text " "data.json";
  file_case "file_png " "img.png";
  file_case "file_pdf " "doc.pdf";
  file_case "file_binary " "blob.bin";
  file_case "file_badutf8 " "badutf8.txt";
  file_case "file_empty " "empty.txt";
  file_case "file_upper_png " "upper.PNG";
  file_case "file_noext " "noext";
  file_case "file_missing " "missing.txt";
  file_case "file_dir " "dir1";
  file_case "file_big " "big.bin";
  file_case "file_absolute " "/tmp/rc-work/note.txt";
  file_case "file_subdir " "sub/inner.md";
  (match
     Run_cmd.prepare_files ~directory:"/tmp/rc-work"
       [ "note.txt"; "img.png"; "missing.txt" ]
   with
   | Ok _ -> lab "files_multi " "ok"
   | Error message -> lab "files_multi " ("err " ^ q message));
  (match
     Run_cmd.prepare_files ~directory:"/tmp/rc-work" [ "note.txt"; "img.png" ]
   with
   | Ok parts ->
       lab "files_ok "
         (Printf.sprintf "%d parts" (List.length parts))
   | Error message -> lab "files_ok " ("err " ^ q message))

(* ---------- section C: fork / resolve_target ---------- *)

let seed_session store ?id ?parentID ?projectID ?agent ?model ?title
    ?directory ?workspaceID ?subpath ?metadata ?permissions () =
  match
    Session_store.create store ?id ?parentID ?projectID ?agent ?model ?title
      ?location:
        (Option.map
           (fun directory -> { Session.directory; workspaceID })
           directory)
      ?subpath ?metadata ?permissions ()
  with
  | Ok session -> session
  | Error (Session_store.Not_found id) -> failwith ("seed parent " ^ id)

let model_a : Message.model_ref =
  { id = "m1"; providerID = "prov"; variant = None }

let model_b : Message.model_ref =
  { id = "m2"; providerID = "prov"; variant = Some "fast" }

let seed_history session =
  ignore (Session.add_message session (Message.user "first question"));
  ignore
    (Session.add_message session
       (Message.assistant ~agent:"build" ~model:model_a ~finish:"stop"
          ~time_completed:1700000005000L
          [ Message.Text { text = "first answer"; native = None } ]));
  ignore
    (Session.add_message session
       (Message.assistant ~agent:"build" ~model:model_a
          [ Message.Text { text = "unsettled"; native = None } ]));
  ignore (Session.add_message session (Message.system "sys note"));
  ignore (Session.add_message session (Message.idle "succeeded"))

let section_c () =
  reset_all ();
  let store = Session_store.create_store () in
  let source =
    seed_session store ~id:"ses_src" ~agent:"plan" ~model:model_a
      ~title:"My Title" ~directory:"/tmp/rc-work" ~projectID:"proj1"
      ~subpath:"sub" ()
  in
  seed_history source;
  let forked = Run_cmd.fork_session store source in
  lab "fork_id " forked.id;
  dump_store store;
  dump_clock ();
  (* fork title increments *)
  let titled =
    seed_session store ~id:"ses_titled" ~title:"Topic (fork #2)"
      ~directory:"/tmp/rc-work" ()
  in
  let forked2 = Run_cmd.fork_session store titled in
  lab "fork_title_inc " (opt_q forked2.title);
  let weird =
    seed_session store ~id:"ses_weird" ~title:"Topic (fork #x)"
      ~directory:"/tmp/rc-work" ()
  in
  let forked3 = Run_cmd.fork_session store weird in
  lab "fork_title_weird " (opt_q forked3.title);
  let untitled =
    seed_session store ~id:"ses_untitled" ~directory:"/tmp/rc-work" ()
  in
  let forked4 = Run_cmd.fork_session store untitled in
  lab "fork_title_none " (opt_q forked4.title);
  (* fork with db face *)
  Sqlite_store.set_seq "ses_src" "msg_000005" 41;
  let forked_db = Run_cmd.fork_session ~db:() store source in
  lab "fork_db_id " forked_db.id;
  List.iter (fun line -> lab "DBLOG " (q line)) !Session_deep.fork_log;
  dump_clock ();
  (* resolve_target *)
  let resolve_case label options explicit_model =
    match
      Run_cmd.resolve_target store options ~directory:"/tmp/rc-work"
        ~explicit_model
    with
    | Ok target ->
        lab label
          (Printf.sprintf "ok sess=%s resume=%s forked=%s agent=%s model=%s"
             target.session.id (bool_s target.resume)
             (opt_q target.forked_from) (q target.agent)
             (opt_model target.model))
    | Error message -> lab label ("err " ^ q message)
  in
  resolve_case "resolve_fresh " (opts ()) None;
  resolve_case "resolve_fresh_model_agent "
    (opts ~agent:"plan" ()) (Some model_b);
  resolve_case "resolve_session " (opts ~session:"ses_src" ()) None;
  resolve_case "resolve_session_fork "
    (opts ~session:"ses_src" ~fork:true ()) None;
  resolve_case "resolve_session_missing_fork "
    (opts ~session:"ses_ghost" ~fork:true ()) None;
  resolve_case "resolve_session_missing_create "
    (opts ~session:"ses_new1" ()) None;
  resolve_case "resolve_variant_only "
    (opts ())
    (Some { Message.id = ""; providerID = ""; variant = Some "fast" });
  dump_store store;
  dump_clock ();
  (* continue: newest root non-archived in directory *)
  reset_all ();
  let store2 = Session_store.create_store () in
  let older =
    seed_session store2 ~id:"ses_older" ~directory:"/tmp/rc-work" ()
  in
  older.time_updated <- 1700000010000L;
  let newer =
    seed_session store2 ~id:"ses_newer" ~directory:"/tmp/rc-work"
      ~agent:"plan" ~model:model_a ()
  in
  newer.time_updated <- 1700000020000L;
  let archived =
    seed_session store2 ~id:"ses_arch" ~directory:"/tmp/rc-work" ()
  in
  archived.time_updated <- 1700000030000L;
  archived.time_archived <- Some 1700000030000L;
  let child =
    seed_session store2 ~id:"ses_child" ~parentID:"ses_newer"
      ~directory:"/tmp/rc-work" ()
  in
  child.time_updated <- 1700000040000L;
  let elsewhere =
    seed_session store2 ~id:"ses_else" ~directory:"/elsewhere" ()
  in
  elsewhere.time_updated <- 1700000050000L;
  let resolve2 label options =
    match
      Run_cmd.resolve_target store2 options ~directory:"/tmp/rc-work"
        ~explicit_model:None
    with
    | Ok target ->
        lab label
          (Printf.sprintf "ok sess=%s resume=%s forked=%s agent=%s model=%s"
             target.session.id (bool_s target.resume)
             (opt_q target.forked_from) (q target.agent)
             (opt_model target.model))
    | Error message -> lab label ("err " ^ q message)
  in
  resolve2 "resolve_continue " (opts ~continue_:true ());
  resolve2 "resolve_continue_fork " (opts ~continue_:true ~fork:true ());
  dump_store store2;
  dump_clock ();
  (* continue with nothing to continue *)
  reset_all ();
  let store3 = Session_store.create_store () in
  (match
     Run_cmd.resolve_target store3 (opts ~continue_:true ())
       ~directory:"/tmp/rc-work" ~explicit_model:None
   with
   | Ok target ->
       lab "resolve_continue_empty "
         (Printf.sprintf "ok sess=%s resume=%s" target.session.id
            (bool_s target.resume))
   | Error message -> lab "resolve_continue_empty " ("err " ^ q message));
  dump_store store3;
  dump_clock ()

(* ---------- section D: execute ---------- *)

let usage_full : Turn.usage =
  {
    contextTokens = Some 100.0;
    inputTokens = Some 80.0;
    outputTokens = Some 30.0;
    nonCachedInputTokens = Some 70.0;
    cacheReadInputTokens = Some 10.0;
    cacheWriteInputTokens = Some 5.0;
    reasoningTokens = Some 12.0;
    totalTokens = Some 110.0;
    cost_usd = Some 0.0125;
    cost_source = Some "provider";
  }

let finish_stop : Turn.finish_details =
  { reason = Turn.Stop; detail = None; raw = None }

let simple_events : Turn.event list =
  [
    Turn.Step_start { index = 0 };
    Turn.Text_start { id = "t1"; native = None };
    Turn.Text_delta { id = "t1"; text = "Hello "; native = None };
    Turn.Text_delta { id = "t1"; text = "world"; native = None };
    Turn.Text_end { id = "t1"; text = None; native = None };
    Turn.Step_finish
      { index = 0; finish = finish_stop; usage = Some usage_full;
        native = None };
    Turn.Finish { finish = finish_stop; usage = Some usage_full; native = None };
  ]

let section_d () =
  (* default format, piped stdout *)
  reset_all ();
  transport_events := simple_events;
  run_execute "exec_default " (Session_store.create_store ())
    (opts ~model:"prov/m1" ()) ();
  (* json format *)
  reset_all ();
  transport_events := simple_events;
  run_execute "exec_json " (Session_store.create_store ())
    (opts ~model:"prov/m1" ~format:Run_cmd.Json ()) ();
  (* tty block rendering + reasoning with thinking *)
  reset_all ();
  transport_events :=
    [
      Turn.Step_start { index = 0 };
      Turn.Reasoning_start { id = "r1"; native = None };
      Turn.Reasoning_delta { id = "r1"; text = "thinking hard"; native = None };
      Turn.Reasoning_end
        { id = "r1"; text = None;
          native = Some [ ("sig", Message.String "abc") ] };
      Turn.Text_end { id = "t1"; text = Some "answer"; native = None };
      Turn.Finish { finish = finish_stop; usage = None; native = None };
    ];
  run_execute "exec_tty_thinking " (Session_store.create_store ())
    (opts ~thinking:true ()) ~is_tty:true ();
  (* reasoning hidden without thinking, json *)
  reset_all ();
  transport_events :=
    [
      Turn.Reasoning_end { id = "r1"; text = Some "secret"; native = None };
      Turn.Text_end { id = "t1"; text = Some "shown"; native = None };
      Turn.Finish { finish = finish_stop; usage = None; native = None };
    ];
  run_execute "exec_json_reasoning_hidden " (Session_store.create_store ())
    (opts ~format:Run_cmd.Json ()) ();
  (* duplicate / non-prefix text ends are suppressed *)
  reset_all ();
  transport_events :=
    [
      Turn.Text_end { id = "t1"; text = Some "same"; native = None };
      Turn.Text_end { id = "t2"; text = Some "same"; native = None };
      Turn.Text_end { id = "t3"; text = Some "different"; native = None };
      Turn.Finish { finish = finish_stop; usage = None; native = None };
    ];
  run_execute "exec_text_dedup " (Session_store.create_store ()) (opts ()) ();
  (* tools: bash, generic, error, json result, progress metadata *)
  reset_all ();
  transport_events :=
    [
      Turn.Step_start { index = 0 };
      Turn.Tool_input_start
        { id = "c1"; name = "bash"; namespace = None;
          providerExecuted = None; native = None };
      Turn.Tool_call
        { id = "c1"; name = "bash";
          input = Message.Object [ ("command", Message.String "ls -la") ];
          namespace = None; providerExecuted = None; native = None };
      Turn.Tool_result
        { id = "c1"; name = "bash"; result = Message.String "file1\nfile2";
          namespace = None; providerExecuted = None; native = None;
          metadata = None };
      Turn.Tool_call
        { id = "c2"; name = "read";
          input = Message.Object [ ("path", Message.String "x.txt") ];
          namespace = None; providerExecuted = None; native = None };
      Turn.Tool_progress
        { id = "c2"; metadata = [ ("lines", Message.Int 3) ] };
      Turn.Tool_result
        { id = "c2"; name = "read";
          result =
            Message.Object
              [ ("type", Message.String "error");
                ("value", Message.String "not found") ];
          namespace = None; providerExecuted = None; native = None;
          metadata = None };
      Turn.Tool_result
        { id = "c3"; name = "calc";
          result =
            Message.Object
              [ ("type", Message.String "json");
                ("value", Message.Object [ ("sum", Message.Int 42) ]) ];
          namespace = None; providerExecuted = None; native = None;
          metadata = Some [ ("ms", Message.Int 7) ] };
      Turn.Tool_result
        { id = "c3"; name = "calc"; result = Message.String "again";
          namespace = None; providerExecuted = None; native = None;
          metadata = None };
      Turn.Finish { finish = finish_stop; usage = None; native = None };
    ];
  run_execute "exec_tools_default " (Session_store.create_store ()) (opts ()) ();
  reset_all ();
  transport_events :=
    [
      Turn.Step_start { index = 0 };
      Turn.Tool_call
        { id = "c1"; name = "bash";
          input = Message.Object [ ("command", Message.String "ls") ];
          namespace = None; providerExecuted = None; native = None };
      Turn.Tool_result
        { id = "c1"; name = "bash"; result = Message.String "out";
          namespace = None; providerExecuted = None; native = None;
          metadata = None };
      Turn.Tool_result
        { id = "c2"; name = "read";
          result =
            Message.Object
              [ ("type", Message.String "error");
                ("value", Message.String "boom") ];
          namespace = None; providerExecuted = None; native = None;
          metadata = None };
      Turn.Step_finish
        { index = 0;
          finish = { reason = Turn.Tool_calls; detail = None; raw = None };
          usage = Some usage_full; native = None };
      Turn.Finish
        { finish = { reason = Turn.Tool_calls; detail = None; raw = None };
          usage = Some usage_full; native = None };
    ];
  run_execute "exec_tools_json " (Session_store.create_store ())
    (opts ~format:Run_cmd.Json ()) ();
  (* transport failure, bare *)
  reset_all ();
  transport_events := [ Turn.Step_start { index = 0 } ];
  transport_result := Error "connection refused";
  run_execute "exec_transport_fail " (Session_store.create_store ()) (opts ()) ();
  (* transport failure with structured error, json *)
  reset_all ();
  transport_result := Error "slow down";
  transport_structured :=
    Some
      { Message.type_ = "provider.rate-limit"; message = "slow down";
        status = Some 429; retryAfterMs = Some 2000 };
  run_execute "exec_transport_structured " (Session_store.create_store ())
    (opts ~format:Run_cmd.Json ()) ();
  (* transport failure, cancelled: no error line *)
  reset_all ();
  transport_result := Error "aborted by user";
  transport_cancelled := Some true;
  run_execute "exec_transport_cancelled " (Session_store.create_store ())
    (opts ()) ();
  (* free-usage classification in recorded failure *)
  reset_all ();
  transport_result := Error "FreeUsageLimitError: quota";
  run_execute "exec_free_limit " (Session_store.create_store ()) (opts ()) ();
  (* no finish event *)
  reset_all ();
  transport_events :=
    [ Turn.Text_end { id = "t1"; text = Some "partial"; native = None } ];
  run_execute "exec_no_finish " (Session_store.create_store ()) (opts ()) ();
  (* finish with error reason *)
  reset_all ();
  transport_events :=
    [
      Turn.Text_end { id = "t1"; text = Some "partial"; native = None };
      Turn.Finish
        { finish =
            { reason = Turn.Error; detail = Some "provider exploded";
              raw = None };
          usage = None; native = None };
    ];
  run_execute "exec_finish_error " (Session_store.create_store ()) (opts ()) ();
  reset_all ();
  transport_events :=
    [
      Turn.Finish
        { finish = { reason = Turn.Error; detail = None; raw = None };
          usage = None; native = None };
    ];
  run_execute "exec_finish_error_default " (Session_store.create_store ())
    (opts ~format:Run_cmd.Json ()) ();
  (* validation / message / file / session id / model / agent failures *)
  reset_all ();
  run_execute "exec_validate_fail " (Session_store.create_store ())
    (opts ~fork:true ()) ();
  reset_all ();
  run_execute "exec_no_message " (Session_store.create_store ())
    (opts ~message:[] ()) ();
  reset_all ();
  run_execute "exec_file_missing " (Session_store.create_store ())
    (opts ~files:[ "missing.txt" ] ()) ();
  reset_all ();
  run_execute "exec_bad_session_id " (Session_store.create_store ())
    (opts ~session:"xyz" ()) ();
  reset_all ();
  run_execute "exec_empty_session_id " (Session_store.create_store ())
    (opts ~session:"" ()) ();
  reset_all ();
  run_execute "exec_bad_model " (Session_store.create_store ())
    (opts ~model:"noslash" ()) ();
  reset_all ();
  agent_rules := [ ("bogus", "Unknown agent: bogus") ];
  run_execute "exec_bad_agent " (Session_store.create_store ())
    (opts ~agent:"bogus" ~model:"prov/m1" ()) ();
  (* files attached: text + image *)
  reset_all ();
  transport_events := simple_events;
  run_execute "exec_files " (Session_store.create_store ())
    (opts ~files:[ "note.txt"; "img.png" ] ()) ();
  (* piped input merged *)
  reset_all ();
  transport_events := simple_events;
  run_execute "exec_piped " (Session_store.create_store ()) (opts ())
    ~piped:"piped text" ();
  (* title + archived on fresh session *)
  reset_all ();
  transport_events := simple_events;
  run_execute "exec_title_archived " (Session_store.create_store ())
    (opts ~title:"" ~archived:true ()) ();
  (* continue existing session *)
  reset_all ();
  let store = Session_store.create_store () in
  let existing =
    seed_session store ~id:"ses_exist" ~directory:"/tmp/rc-work"
      ~agent:"plan" ~model:model_a ~title:"Old" ()
  in
  seed_history existing;
  transport_events := simple_events;
  run_execute "exec_continue " store (opts ~continue_:true ()) ();
  (* fork existing session, archived applies *)
  reset_all ();
  let store2 = Session_store.create_store () in
  let source =
    seed_session store2 ~id:"ses_forksrc" ~directory:"/tmp/rc-work"
      ~title:"Fork Me" ()
  in
  seed_history source;
  transport_events := simple_events;
  run_execute "exec_fork " store2
    (opts ~session:"ses_forksrc" ~fork:true ~archived:true ()) ();
  (* explicit session id creates with that id *)
  reset_all ();
  transport_events := simple_events;
  run_execute "exec_explicit_session " (Session_store.create_store ())
    (opts ~session:"ses_chosen" ~worktree:(Run_cmd.Named "feat") ()) ();
  (* multi-step: second step_start after finish resets fold *)
  reset_all ();
  transport_events :=
    [
      Turn.Step_start { index = 0 };
      Turn.Text_end { id = "t1"; text = Some "step one"; native = None };
      Turn.Step_finish
        { index = 0; finish = finish_stop; usage = None; native = None };
      Turn.Step_start { index = 1 };
      Turn.Text_end { id = "t2"; text = Some "step two"; native = None };
      Turn.Step_finish
        { index = 1; finish = finish_stop; usage = None; native = None };
      Turn.Finish { finish = finish_stop; usage = None; native = None };
    ];
  run_execute "exec_multi_step " (Session_store.create_store ())
    (opts ~format:Run_cmd.Json ()) ();
  (* run_args: parse error and success *)
  reset_all ();
  let store3 = Session_store.create_store () in
  let outcome =
    Run_cmd.run_args ~store:store3 ~transport ~sink:(make_sink false)
      ~directory:"/tmp/rc-work" [ "--bogus"; "hi" ]
  in
  lab "run_args_parse_error " (render_outcome outcome);
  drain_sink ();
  dump_store store3;
  dump_clock ();
  reset_all ();
  transport_events := simple_events;
  let store4 = Session_store.create_store () in
  let outcome =
    Run_cmd.run_args ~store:store4 ~transport ~sink:(make_sink false)
      ~directory:"/tmp/rc-work"
      [ "--format"; "json"; "--model"; "prov/m1"; "hello"; "there" ]
  in
  lab "run_args_ok " (render_outcome outcome);
  drain_sink ();
  dump_calls ();
  dump_store store4;
  dump_clock ();
  (* tokens_of_usage edges *)
  let tokens_case label usage =
    lab label (canon_tokens (Turn.tokens_of_usage usage))
  in
  tokens_case "tokens_none " None;
  tokens_case "tokens_full " (Some usage_full);
  tokens_case "tokens_negative "
    (Some
       { usage_full with
         nonCachedInputTokens = Some (-5.0);
         outputTokens = Some 10.0;
         reasoningTokens = Some 25.0 });
  tokens_case "tokens_nan "
    (Some { usage_full with outputTokens = Some nan; reasoningTokens = None })

(* ---------- fixture + main ---------- *)

let write_file path content =
  let channel = open_out_bin path in
  output_string channel content;
  close_out channel

let setup_fixture () =
  let dir = "/tmp/rc-work" in
  (try Unix.mkdir dir 0o755 with Unix.Unix_error _ -> ());
  (try Unix.mkdir (dir ^ "/dir1") 0o755 with Unix.Unix_error _ -> ());
  (try Unix.mkdir (dir ^ "/sub") 0o755 with Unix.Unix_error _ -> ());
  write_file (dir ^ "/note.txt") "hello\nworld";
  write_file (dir ^ "/data.json") "{\"a\":1}";
  write_file (dir ^ "/img.png") "\x89PNG\r\n\x1a\n\x00\x01\x02";
  write_file (dir ^ "/upper.PNG") "\x89PNG\r\n\x1a\n\x00\x01\x02";
  write_file (dir ^ "/doc.pdf") "%PDF-1.4\nbinary\x00\x01";
  write_file (dir ^ "/blob.bin") "\x00\x01\x02\x03\x04\x05";
  write_file (dir ^ "/badutf8.txt") "bad \xff\xfe text";
  write_file (dir ^ "/empty.txt") "";
  write_file (dir ^ "/noext") "plain text";
  write_file (dir ^ "/sub/inner.md") "# inner";
  (* sparse >10MiB *)
  let channel = open_out_bin (dir ^ "/big.bin") in
  seek_out channel (10 * 1024 * 1024);
  output_char channel 'x';
  close_out channel

let () =
  setup_fixture ();
  section_a ();
  section_b ();
  section_c ();
  section_d ();
  lab "done " "run_cmd"
