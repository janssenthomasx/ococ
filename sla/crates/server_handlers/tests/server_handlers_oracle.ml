(* Differential oracle for server_handlers: real lib/server_handlers.ml
   over scripted host stubs. Each case builds a fresh store/deep/ctx
   with scripted clock/id counters and prints responses, the host log
   and a state dump in the exact format the SLA harness mirrors. *)

let fix_root = Sys.argv.(1)
let fix_work = fix_root ^ "/work"
let fix_home = fix_root ^ "/home"
let fix_proj = fix_root ^ "/proj"
let fix_proj2 = fix_root ^ "/proj2"
let fix_plain = fix_root ^ "/plain"

let out s =
  print_string s;
  print_char '\n'

let esc s =
  let b = Buffer.create (String.length s + 16) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' -> Buffer.add_string b "\\n"
      | '\r' -> Buffer.add_string b "\\r"
      | _ -> Buffer.add_char b c)
    s;
  Buffer.contents b

let is_hex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

let normalize s =
  let n = String.length s in
  let b = Buffer.create (n + 16) in
  let i = ref 0 in
  while !i < n do
    if
      !i + 12 <= n
      && String.sub s !i 4 = "err_"
      && is_hex s.[!i + 4] && is_hex s.[!i + 5] && is_hex s.[!i + 6]
      && is_hex s.[!i + 7] && is_hex s.[!i + 8] && is_hex s.[!i + 9]
      && is_hex s.[!i + 10] && is_hex s.[!i + 11]
    then begin
      Buffer.add_string b "err_#";
      i := !i + 12
    end
    else if !i + 6 <= n && String.sub s !i 6 = "\"pid\":" then begin
      Buffer.add_string b "\"pid\":4242";
      i := !i + 6;
      while !i < n && s.[!i] >= '0' && s.[!i] <= '9' do
        incr i
      done
    end
    else begin
      Buffer.add_char b s.[!i];
      incr i
    end
  done;
  Buffer.contents b

let print_resp = function
  | None -> out "STATUS none"
  | Some (r : Http_server.response) ->
      out ("STATUS " ^ string_of_int r.status);
      List.iter (fun (k, v) -> out ("H " ^ k ^ ": " ^ v)) r.headers;
      out ("BODY " ^ esc (normalize r.body))

(* ---------- global hook registration (once) ---------- *)

let () =
  Session_deep.repl_cancel_hook :=
    (fun sid -> Host_log.log ("repl_cancel " ^ sid));
  Session_deep.repl_forget_hook :=
    (fun sid -> Host_log.log ("repl_forget " ^ sid));
  Session_deep.set_form_event_hook (fun event ->
      match event with
      | Session_deep.Form_created entry ->
          Host_log.log ("form_event created " ^ entry.form_id)
      | Session_deep.Form_replied (entry, _) ->
          Host_log.log ("form_event replied " ^ entry.form_id)
      | Session_deep.Form_cancelled entry ->
          Host_log.log ("form_event cancelled " ^ entry.form_id));
  Permission.set_event_hook (fun event ->
      match event with
      | Permission.Asked request ->
          Host_log.log ("permission_asked " ^ request.id)
      | Permission.Replied { session_id; request_id; reply } ->
          Host_log.log
            ("permission_replied " ^ session_id ^ " " ^ request_id ^ " "
           ^ Permission.reply_to_string reply))

(* ---------- fresh environment ---------- *)

type env = {
  ctx : Server_handlers.context;
  store : Session_store.t;
  deep : Session_deep.state;
}

let reset_gap () =
  let st = Server_gap.default_state in
  Hashtbl.clear st.Server_gap.collections;
  st.Server_gap.policies <- [];
  st.Server_gap.flags <- Json.Null;
  st.Server_gap.events <- [];
  st.Server_gap.opened_locations <- [];
  st.Server_gap.db <- None;
  st.Server_gap.shell <- None;
  st.Server_gap.asset_publish <- None;
  st.Server_gap.asset_following <- [];
  st.Server_gap.push_session_lookup <- None;
  st.Server_gap.automation_prompt <- None;
  Server_gap.script_asset_diffs := [];
  Server_gap.script_default := []

let fresh ?(agents = []) ?(project_id = "") () =
  Message.Identifier.scripted_counter := 1;
  Message.scripted_now := 1700000000000L;
  Host_log.reset ();
  Session_deep.all_states := [];
  reset_gap ();
  Sqlite_store.script_assets := [];
  Sqlite_store.script_revert_seq := [];
  Sqlite_store.script_events := [];
  Sqlite_store.script_stats_main := None;
  Sqlite_store.script_stats_models := None;
  Sqlite_store.script_stats_tools := None;
  Sqlite_store.script_stats_activity := None;
  Sqlite_store.script_stats_compaction := None;
  Session_execution.running := [];
  Session_execution.interrupted := [];
  Background_jobs.clear ();
  Shell_registry.script_create_error := None;
  Shell_registry.script_created := None;
  Shell_registry.script_terminal := None;
  Shell_registry.script_get_missing := false;
  Shell_registry.script_output_missing := false;
  Shell_registry.script_output_text := "";
  Snapshot.script_captures := [];
  Snapshot.script_diffs := [];
  Project_id.script_table := [];
  Goal_wire.script_present := false;
  Goal_wire.script_result := Ok false;
  Worktree_wire.script_responses := [];
  Tool_bash.script_truncate := ("", false);
  Server_handlers.command_hook := None;
  Server_handlers.generate_hook := None;
  Permission.waiters := [];
  Permission.waiter_seq := 0;
  Hashtbl.clear Session_environment.global.environments;
  Hashtbl.clear Instructions.origin_versions;
  Hashtbl.clear Server_handlers.instruction_entries;
  let store = Session_store.create_store () in
  let deep = Session_deep.make_state () in
  let ctx =
    Server_handlers.make_context ~directory:fix_work ~project_id ~agents
      ~version:"9.9.9" ~urls:[ "http://127.0.0.1:4096" ] ~tmp:"/tmp/opencode"
      ~hostname:"testhost" ~deep
      ~compaction_wake:(fun sid -> Host_log.log ("compaction_wake " ^ sid))
      ~prompt_wake:(fun sid -> Host_log.log ("prompt_wake " ^ sid))
      ~on_inbox_enqueued:
        (fun ~session_id:_ ~inbox_id:_ ~item ~location ->
          Host_log.log
            ("on_inbox_enqueued loc=" ^ string_of_bool location ^ " item="
           ^ Json.to_string item))
      ~prompt_wake_inbox:
        (fun ~session_id ~inbox_id:_ ->
          Host_log.log ("prompt_wake_inbox " ^ session_id))
      ~on_skill_activated:
        (fun ~session_id ~id ~name ~text ->
          Host_log.log
            ("on_skill_activated "
            ^ Json.to_string
                (Json.Object
                   [
                     ("sessionID", Json.String session_id);
                     ("id", Json.String id);
                     ("name", Json.String name);
                     ("text", Json.String text);
                   ])))
      ~persist_session:
        (fun session -> Host_log.log ("persist " ^ Session.id session))
      store
  in
  { ctx; store; deep }

(* ---------- request helpers ---------- *)

let req ?(method_ = "POST") ?(path = "/api/session") ?(query = [])
    ?(headers = []) ?(body = "") () : Http_server.request =
  { method_; path; query; headers; body }

let call env operation ?(params = []) (request : Http_server.request) =
  let route : Protocol.route =
    {
      group = "session";
      method_ = request.method_;
      operation;
      path = request.path;
      experimental = false;
    }
  in
  Server_handlers.handler env.ctx request route params

let callp env operation ?params ?query ?headers ?body () =
  print_resp (call env operation ?params (req ?query ?headers ?body ()))

(* ---------- seeding helpers ---------- *)

let loc directory : Session.location = { directory; workspaceID = None }

let seed_session env ?id ?parentID ?projectID ?agent ?model ?title ?location
    ?subpath ?metadata ?permissions () =
  match
    Session_store.create env.store ?id ?parentID ?projectID ?agent ?model
      ?title ?location ?subpath ?metadata ?permissions ()
  with
  | Ok session -> session
  | Error (Session_store.Not_found pid) -> failwith ("seed parent " ^ pid)

let add_msg env session_id message =
  match Session_store.append_message env.store session_id message with
  | Ok _ -> ()
  | Error _ -> failwith ("add_msg " ^ session_id)

let user_msg ?id ?time_created ?metadata ?files ?agents ?skills text =
  Message.user ?id ?time_created ?metadata ?files ?agents ?skills text

let asst_msg ?id ?time_created ?time_completed ?cost ?tokens ?finish
    ?snapshot ?error ?retry ?agent content =
  Message.assistant ?id ?time_created ?time_completed ?cost ?tokens ?finish
    ?snapshot ?error ?retry
    ~agent:(Option.value agent ~default:"build")
    ~model:{ Message.id = "m1"; providerID = "prov"; variant = None }
    content

let text_part text : Message.assistant_content =
  Message.Text { text; native = None }

let tool_part ?(id = "call1") ?(name = "read") ?executed ?time_ran
    ?time_completed ~time_created state : Message.assistant_content =
  Message.Tool
    {
      id;
      name;
      executed;
      native = None;
      state;
      time_created;
      time_ran;
      time_completed;
    }

let tokens i o r cr cw : Message.tokens =
  {
    input = i;
    output = o;
    reasoning = r;
    cache_read = cr;
    cache_write = cw;
  }

(* ---------- state dump ---------- *)

let dump env =
  List.iter
    (fun session ->
      out ("SES " ^ Json.to_string (Server_handlers.info_json env.ctx session)))
    env.store.table;
  List.iter
    (fun session ->
      let sid = Session.id session in
      List.iter
        (fun message ->
          out
            ("MSG " ^ sid ^ " "
            ^ Json.to_string
                (Session_cmd.json_of_message_json
                   (Message_json.to_json message))))
        (Session.history session))
    env.store.table;
  List.iter
    (fun session ->
      let sid = Session.id session in
      List.iter
        (fun item ->
          out ("INBOX " ^ Json.to_string (Session_deep.inbox_item_json item)))
        (Session_deep.inbox_list env.deep sid))
    env.store.table;
  List.iter
    (fun form_id ->
      match Session_deep.form_get env.deep form_id with
      | Some entry ->
          out ("FORM " ^ Json.to_string (Session_deep.form_detail_json entry))
      | None -> ())
    !(env.deep.form_order);
  List.iter
    (fun request ->
      out
        ("PERM "
        ^ Json.to_string (Server_handlers.permission_request_json request)))
    (Permission.pending_requests ());
  List.iter
    (fun (type_, data, id) ->
      out
        ("EVT " ^ type_ ^ " " ^ Json.to_string data
        ^ (match id with Some i -> " id=" ^ i | None -> "")))
    (Server_gap.drain_events_with_id Server_gap.default_state);
  List.iter
    (fun session ->
      let sid = Session.id session in
      match Session_environment.get Session_environment.global sid with
      | Some vars ->
          List.iter (fun (k, v) -> out ("ENV " ^ sid ^ " " ^ k ^ "=" ^ v)) vars
      | None -> ())
    env.store.table;
  List.iter
    (fun session ->
      let sid = Session.id session in
      match Hashtbl.find_opt Server_handlers.instruction_entries sid with
      | Some entries ->
          List.iter
            (fun (k, v) ->
              out ("INSTR " ^ sid ^ " " ^ k ^ " " ^ Json.to_string v))
            (List.sort (fun (a, _) (b, _) -> String.compare a b) entries)
      | None -> ())
    env.store.table;
  List.iter
    (fun (dir, _, _) -> out ("LOC " ^ dir))
    Server_gap.default_state.opened_locations;
  List.iter
    (fun (entry : Background_jobs.blocking) ->
      out ("BG " ^ entry.b_id ^ " " ^ string_of_bool entry.b_backgrounded))
    (List.sort
       (fun (a : Background_jobs.blocking) b -> String.compare a.b_id b.b_id)
       !Background_jobs.blocking_entries);
  List.iter
    (fun sid -> out ("EXEC " ^ sid))
    (List.sort String.compare !Session_execution.running);
  List.iter
    (fun sid -> out ("ACTIVE " ^ sid))
    (List.sort String.compare
       (Hashtbl.fold (fun k _ acc -> k :: acc) env.deep.active []));
  out
    ("CTR id=" ^ string_of_int !Message.Identifier.scripted_counter ^ " now="
   ^ Int64.to_string !Message.scripted_now)

let case_env name make f =
  out ("CASE " ^ name);
  let env = make () in
  f env;
  out "LOG";
  List.iter (fun line -> out ("L " ^ esc line)) (Host_log.all ());
  out "STATE";
  dump env

let case name f = case_env name (fun () -> fresh ()) f

(* ---------- group 2 helpers ---------- *)

let attach_snapshot env captures diffs =
  Session_deep.attach_snapshot env.deep
    (Snapshot.create ~directory:fix_work ~project_directory:fix_work
       ~data:"" ~project_id:"" ~vcs_git:false ());
  Snapshot.script_captures := captures;
  Snapshot.script_diffs := diffs

let fdiff file patch additions deletions status : Tool_edit.file_diff =
  { file; patch; additions; deletions; status }

let mark_deep_active env sid = Session_deep.mark_active env.deep sid true

let mark_exec_active sid =
  Session_execution.running := sid :: !Session_execution.running

let seed_closed env =
  seed_session env ~id:"ses_closed"
    ~metadata:
      [
        ( "codemodeAgent",
          Json.Object
            [
              ("childID", Json.String "ses_closed");
              ("structured", Json.Bool true);
              ("closed", Json.Bool true);
            ] );
      ]
    ()

let snap start end_ files : Message.assistant_snapshot = { start; end_; files }

let set_policies policies =
  Server_gap.set_policies Server_gap.default_state policies

let seed_saved items =
  Server_gap.seed Server_gap.default_state "permission_saved" items

let jobj fields = Json.Object fields
let jstr s = Json.String s
let jarr items = Json.Array items

(* ================= group 1: info / create / get / list / update ================= *)

let () =
  case "server_info" (fun env -> callp env "server.info" ());

  case "create_basic" (fun env ->
      callp env "session.create" ~body:"{}" ();
      callp env "session.create" ~body:"{\"title\":\"Hello\"}" ();
      callp env "session.create" ~body:"{\"id\":\"ses_custom\"}" ();
      callp env "session.create" ~body:"{\"id\":\"ses_custom\"}" ());

  case "create_parent" (fun env ->
      let _parent =
        seed_session env ~id:"ses_p" ~title:"Parent" ~agent:"build"
          ~location:(loc fix_proj) ()
      in
      callp env "session.create" ~body:"{\"parentID\":\"ses_p\"}" ();
      callp env "session.create" ~body:"{\"parentID\":\"ses_missing\"}" ());

  case "create_location" (fun env ->
      callp env "session.create"
        ~body:("{\"location\":{\"directory\":\"" ^ fix_proj ^ "\"}}")
        ();
      callp env "session.create"
        ~body:
          ("{\"location\":{\"directory\":\"" ^ fix_proj
         ^ "/sub\",\"workspaceID\":\"ws1\"}}")
        ();
      callp env "session.create"
        ~body:"{\"location\":{\"directory\":\"relative\"}}" ();
      callp env "session.create" ~body:"{\"location\":{\"directory\":\"\"}}"
        ();
      callp env "session.create" ~body:"{\"location\":5}" ());

  case "create_fields" (fun env ->
      callp env "session.create"
        ~body:
          "{\"model\":{\"id\":\"m1\",\"providerID\":\"prov\",\"variant\":\"v1\"},\"agent\":\"build\",\"metadata\":{\"k\":\"v\",\"n\":3},\"permissions\":[{\"action\":\"read\",\"resource\":\"*\",\"effect\":\"allow\"}]}"
        ();
      callp env "session.create" ~body:"{\"model\":{\"id\":\"m1\"}}" ();
      callp env "session.create" ~body:"{\"model\":{\"providerID\":\"p\"}}" ();
      callp env "session.create"
        ~body:"{\"model\":{\"id\":5,\"providerID\":\"p\"}}" ();
      callp env "session.create" ~body:"{\"model\":5}" ();
      callp env "session.create" ~body:"{\"title\":5}" ();
      callp env "session.create" ~body:"not json" ();
      callp env "session.create" ~body:"[1,2]" ();
      callp env "session.create" ~body:"" ());

  case "get_basic" (fun env ->
      let _s = seed_session env ~id:"ses_a" ~title:"Alpha" () in
      callp env "session.get" ~params:[ ("sessionID", "ses_a") ] ();
      callp env "session.get" ~params:[ ("sessionID", "ses_nope") ] ();
      callp env "session.get" ();
      callp env "session.get" ~params:[ ("sessionID", "bad") ] ());

  case "list_basic" (fun env ->
      let _a = seed_session env ~id:"ses_a" ~title:"Alpha" () in
      let _b = seed_session env ~id:"ses_b" ~title:"Beta" () in
      let _c =
        seed_session env ~id:"ses_c" ~title:"Child" ~parentID:"ses_a" ()
      in
      callp env "session.list" ();
      callp env "session.list" ~query:[ ("order", "asc") ] ();
      callp env "session.list" ~query:[ ("limit", "2") ] ();
      callp env "session.list" ~query:[ ("parentID", "null") ] ();
      callp env "session.list" ~query:[ ("parentID", "ses_a") ] ();
      callp env "session.list" ~query:[ ("search", "alp") ] ();
      callp env "session.list" ~query:[ ("search", "zzz") ] ());

  case "list_cursor" (fun env ->
      let _a = seed_session env ~id:"ses_a" ~title:"Alpha" () in
      let _b = seed_session env ~id:"ses_b" ~title:"Beta" () in
      let _c = seed_session env ~id:"ses_c" ~title:"Gamma" () in
      let resp = call env "session.list" (req ~query:[ ("limit", "2") ] ()) in
      print_resp resp;
      let next_cursor =
        match resp with
        | Some r -> (
            match Json.parse r.body with
            | Ok json -> (
                match Json.find "cursor" json with
                | Some cursor -> (
                    match Json.find "next" cursor with
                    | Some (Json.String s) -> s
                    | _ -> "")
                | None -> "")
            | Error _ -> "")
        | None -> ""
      in
      out ("CURSOR " ^ next_cursor);
      callp env "session.list" ~query:[ ("cursor", next_cursor) ] ();
      callp env "session.list" ~query:[ ("cursor", "garbage!!") ] ();
      callp env "session.list" ~query:[ ("cursor", "aGVsbG8") ] ());

  case "list_errors" (fun env ->
      let _a = seed_session env ~id:"ses_a" () in
      callp env "session.list" ~query:[ ("limit", "0") ] ();
      callp env "session.list" ~query:[ ("limit", "-3") ] ();
      callp env "session.list" ~query:[ ("limit", "abc") ] ();
      callp env "session.list" ~query:[ ("limit", "2.5") ] ();
      callp env "session.list" ~query:[ ("limit", "1e3") ] ();
      callp env "session.list" ~query:[ ("order", "up") ] ();
      callp env "session.list" ~query:[ ("parentID", "xyz") ] ();
      callp env "session.list" ~query:[ ("archived", "yes") ] ();
      callp env "session.list" ~query:[ ("limit", "1"); ("limit", "2") ] ();
      callp env "session.list"
        ~query:[ ("limit", "1"); ("limit", "2"); ("order", "up") ]
        ();
      callp env "session.list"
        ~query:[ ("order", "up"); ("limit", "1"); ("limit", "2") ]
        ());

  case "list_filters" (fun env ->
      let _a =
        seed_session env ~id:"ses_a" ~title:"Alpha" ~location:(loc fix_proj)
          ~projectID:"proj1" ()
      in
      let _b =
        seed_session env ~id:"ses_b" ~title:"Beta" ~location:(loc fix_proj2)
          ~projectID:"proj2" ()
      in
      let _c =
        seed_session env ~id:"ses_c" ~title:"Gamma" ~location:(loc fix_proj)
          ~projectID:"proj1" ~subpath:"sub" ()
      in
      callp env "session.list" ~query:[ ("directory", fix_proj) ] ();
      callp env "session.list" ~query:[ ("project", "proj1") ] ();
      callp env "session.list"
        ~query:[ ("project", "proj1"); ("subpath", "sub") ]
        ();
      callp env "session.list"
        ~query:[ ("project", "proj1"); ("subpath", "") ]
        ();
      callp env "session.list" ~query:[ ("subpath", "sub") ] ();
      callp env "session.list" ~query:[ ("archived", "true") ] ();
      callp env "session.update" ~params:[ ("sessionID", "ses_b") ]
        ~body:"{\"archived\":true}" ();
      callp env "session.list" ~query:[ ("archived", "true") ] ();
      callp env "session.list" ~query:[ ("archived", "false") ] ());

  case "update_basic" (fun env ->
      let _s = seed_session env ~id:"ses_a" ~title:"Alpha" () in
      callp env "session.update" ~params:[ ("sessionID", "ses_a") ]
        ~body:"{\"title\":\"Renamed\"}" ();
      callp env "session.update" ~params:[ ("sessionID", "ses_a") ]
        ~body:"{\"title\":\"\"}" ();
      callp env "session.update" ~params:[ ("sessionID", "ses_a") ]
        ~body:"{\"metadata\":{\"x\":1}}" ();
      callp env "session.update" ~params:[ ("sessionID", "ses_a") ]
        ~body:"{\"metadata\":{}}" ();
      callp env "session.update" ~params:[ ("sessionID", "ses_a") ]
        ~body:
          "{\"permissions\":[{\"action\":\"edit\",\"resource\":\"*\",\"effect\":\"deny\"}]}"
        ();
      callp env "session.update" ~params:[ ("sessionID", "ses_a") ]
        ~body:"{\"archived\":true}" ();
      callp env "session.update" ~params:[ ("sessionID", "ses_a") ]
        ~body:"{\"archived\":true}" ();
      callp env "session.update" ~params:[ ("sessionID", "ses_a") ]
        ~body:"{\"archived\":false}" ();
      callp env "session.update" ~params:[ ("sessionID", "ses_missing") ]
        ~body:"{\"title\":\"x\"}" ();
      callp env "session.get" ~params:[ ("sessionID", "ses_a") ] ());

  case "remove_basic" (fun env ->
      let _a = seed_session env ~id:"ses_a" () in
      let _b = seed_session env ~id:"ses_b" ~parentID:"ses_a" () in
      let _c = seed_session env ~id:"ses_c" ~parentID:"ses_b" () in
      let _d = seed_session env ~id:"ses_d" () in
      callp env "session.remove" ~params:[ ("sessionID", "ses_a") ] ();
      callp env "session.remove" ~params:[ ("sessionID", "ses_a") ] ();
      callp env "session.list" ());

  case "switch_agent_model" (fun env ->
      let _s = seed_session env ~id:"ses_a" ~agent:"build" () in
      callp env "session.switchAgent" ~params:[ ("sessionID", "ses_a") ]
        ~body:"{\"agent\":\"plan\"}" ();
      callp env "session.switchAgent" ~params:[ ("sessionID", "ses_a") ]
        ~body:"{\"agent\":\"plan\"}" ();
      callp env "session.switchAgent" ~params:[ ("sessionID", "ses_a") ]
        ~body:"{}" ();
      callp env "session.switchModel" ~params:[ ("sessionID", "ses_a") ]
        ~body:"{\"model\":{\"id\":\"m1\",\"providerID\":\"prov\"}}" ();
      callp env "session.switchModel" ~params:[ ("sessionID", "ses_a") ]
        ~body:"{\"model\":{\"id\":\"m2\",\"providerID\":\"prov\"}}" ();
      callp env "session.switchModel" ~params:[ ("sessionID", "ses_a") ]
        ~body:"{\"model\":{\"id\":\"m2\",\"providerID\":\"prov\"}}" ();
      callp env "session.switchModel" ~params:[ ("sessionID", "ses_a") ]
        ~body:"{}" ())

(* ================= group 1b: prompt / messages ================= *)

let () =
  case "prompt_basic" (fun env ->
      let _s = seed_session env ~id:"ses_a" () in
      callp env "session.prompt" ~params:[ ("sessionID", "ses_a") ]
        ~body:"{\"text\":\"hello\"}" ();
      callp env "session.prompt" ~params:[ ("sessionID", "ses_a") ]
        ~body:"{\"text\":\"queued\",\"delivery\":\"queue\"}" ();
      callp env "session.prompt" ~params:[ ("sessionID", "ses_a") ]
        ~body:"{\"text\":\"no resume\",\"resume\":false}" ();
      callp env "session.prompt" ~params:[ ("sessionID", "ses_a") ]
        ~body:"{\"id\":\"msg_fixed\",\"text\":\"fixed id\"}" ());

  case "prompt_idempotent" (fun env ->
      let _s = seed_session env ~id:"ses_a" () in
      let _t = seed_session env ~id:"ses_b" () in
      callp env "session.prompt" ~params:[ ("sessionID", "ses_a") ]
        ~body:"{\"id\":\"msg_x\",\"text\":\"first\",\"resume\":false}" ();
      callp env "session.prompt" ~params:[ ("sessionID", "ses_a") ]
        ~body:"{\"id\":\"msg_x\",\"text\":\"second\",\"resume\":false}" ();
      callp env "session.prompt" ~params:[ ("sessionID", "ses_b") ]
        ~body:"{\"id\":\"msg_x\",\"text\":\"other\"}" ();
      callp env "session.prompt" ~params:[ ("sessionID", "ses_a") ]
        ~body:"{\"id\":\"msg_y\",\"text\":\"stored\"}" ();
      callp env "session.prompt" ~params:[ ("sessionID", "ses_a") ]
        ~body:"{\"id\":\"msg_y\",\"text\":\"stored again\"}" ();
      callp env "session.prompt" ~params:[ ("sessionID", "ses_b") ]
        ~body:"{\"id\":\"msg_y\",\"text\":\"cross\"}" ());

  case "prompt_errors" (fun env ->
      let _s = seed_session env ~id:"ses_a" () in
      callp env "session.prompt" ~params:[ ("sessionID", "ses_a") ] ~body:"{}"
        ();
      callp env "session.prompt" ~params:[ ("sessionID", "ses_a") ]
        ~body:"{\"text\":\"x\",\"delivery\":\"later\"}" ();
      callp env "session.prompt" ~params:[ ("sessionID", "ses_a") ]
        ~body:"{\"text\":\"x\",\"delivery\":null}" ();
      callp env "session.prompt" ~params:[ ("sessionID", "ses_missing") ]
        ~body:"{\"text\":\"x\"}" ();
      callp env "session.prompt" ~body:"{\"text\":\"x\"}" ());

  case "prompt_attachments" (fun env ->
      let _s = seed_session env ~id:"ses_a" () in
      callp env "session.prompt" ~params:[ ("sessionID", "ses_a") ]
        ~body:
          "{\"text\":\"with files\",\"files\":[{\"uri\":\"file:///tmp/a.txt\",\"source\":{\"type\":\"uri\",\"uri\":\"file:///tmp/a.txt\"},\"name\":\"a.txt\"}],\"agents\":[{\"name\":\"build\"}],\"metadata\":{\"k\":\"v\"}}"
        ());

  case "messages_basic" (fun env ->
      let _s = seed_session env ~id:"ses_a" () in
      add_msg env "ses_a" (user_msg ~id:"msg_1" "first");
      add_msg env "ses_a"
        (asst_msg ~id:"msg_2" ~time_completed:1700000005000L
           [ text_part "reply" ]);
      add_msg env "ses_a" (user_msg ~id:"msg_3" "second");
      callp env "session.messages" ~params:[ ("sessionID", "ses_a") ] ();
      callp env "session.messages" ~params:[ ("sessionID", "ses_a") ]
        ~query:[ ("order", "asc") ] ();
      callp env "session.messages" ~params:[ ("sessionID", "ses_a") ]
        ~query:[ ("limit", "2") ] ();
      callp env "session.messages" ~params:[ ("sessionID", "ses_a") ]
        ~query:[ ("type", "user") ] ();
      callp env "session.messages" ~params:[ ("sessionID", "ses_a") ]
        ~query:[ ("type", "assistant") ] ();
      callp env "session.message"
        ~params:[ ("sessionID", "ses_a"); ("messageID", "msg_2") ]
        ();
      callp env "session.message"
        ~params:[ ("sessionID", "ses_a"); ("messageID", "msg_nope") ]
        ());

  case "messages_cursor" (fun env ->
      let _s = seed_session env ~id:"ses_a" () in
      add_msg env "ses_a" (user_msg ~id:"msg_1" "one");
      add_msg env "ses_a" (user_msg ~id:"msg_2" "two");
      add_msg env "ses_a" (user_msg ~id:"msg_3" "three");
      add_msg env "ses_a" (user_msg ~id:"msg_4" "four");
      let resp =
        call env "session.messages"
          (req ~query:[ ("limit", "2") ] ())
          ~params:[ ("sessionID", "ses_a") ]
      in
      print_resp resp;
      let next_cursor =
        match resp with
        | Some r -> (
            match Json.parse r.body with
            | Ok json -> (
                match Json.find "cursor" json with
                | Some cursor -> (
                    match Json.find "next" cursor with
                    | Some (Json.String s) -> s
                    | _ -> "")
                | None -> "")
            | Error _ -> "")
        | None -> ""
      in
      out ("CURSOR " ^ next_cursor);
      callp env "session.messages" ~params:[ ("sessionID", "ses_a") ]
        ~query:[ ("cursor", next_cursor) ] ();
      callp env "session.messages" ~params:[ ("sessionID", "ses_a") ]
        ~query:[ ("cursor", next_cursor); ("order", "asc") ] ();
      callp env "session.messages" ~params:[ ("sessionID", "ses_a") ]
        ~query:[ ("cursor", "junk") ] ());

  case "messages_errors" (fun env ->
      let _s = seed_session env ~id:"ses_a" () in
      callp env "session.messages" ~params:[ ("sessionID", "ses_a") ]
        ~query:[ ("limit", "0") ] ();
      callp env "session.messages" ~params:[ ("sessionID", "ses_a") ]
        ~query:[ ("limit", "201") ] ();
      callp env "session.messages" ~params:[ ("sessionID", "ses_a") ]
        ~query:[ ("limit", "abc") ] ();
      callp env "session.messages" ~params:[ ("sessionID", "ses_a") ]
        ~query:[ ("order", "sideways") ] ();
      callp env "session.messages" ~params:[ ("sessionID", "ses_a") ]
        ~query:[ ("type", "bogus") ] ();
      callp env "session.messages" ~params:[ ("sessionID", "ses_missing") ]
        ())


(* ================= group 2 ================= *)

let () =
  case "fork_basic" (fun env ->
      ignore (seed_session env ~id:"ses_a" ~title:"Work" ());
      add_msg env "ses_a" (user_msg ~id:"msg_1" "one");
      add_msg env "ses_a"
        (asst_msg ~id:"msg_2" ~time_completed:1700000005000L
           [ text_part "reply" ]);
      add_msg env "ses_a" (user_msg ~id:"msg_3" "two");
      add_msg env "ses_a" (asst_msg ~id:"msg_4" [ text_part "pending" ]);
      ignore (seed_session env ~id:"ses_e" ());
      callp env "session.fork" ~params:[ ("sessionID", "ses_a") ] ~body:"{}" ();
      callp env "session.fork" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"before":"msg_3"}|} ();
      callp env "session.fork" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"before":"msg_2"}|} ();
      callp env "session.fork" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"before":"msg_nope"}|} ();
      callp env "session.fork" ~params:[ ("sessionID", "ses_e") ] ~body:"{}" ();
      callp env "session.fork" ~params:[ ("sessionID", "ses_missing") ]
        ~body:"{}" ())

let () =
  case "fork_title" (fun env ->
      ignore (seed_session env ~id:"ses_a" ~title:"Work (fork #1)" ());
      add_msg env "ses_a" (user_msg ~id:"msg_1" "one");
      callp env "session.fork" ~params:[ ("sessionID", "ses_a") ] ~body:"{}" ();
      ignore (seed_session env ~id:"ses_b" ~title:"Plan (fork #x)" ());
      add_msg env "ses_b" (user_msg ~id:"msg_1" "one");
      callp env "session.fork" ~params:[ ("sessionID", "ses_b") ] ~body:"{}" ();
      ignore (seed_session env ~id:"ses_c" ());
      add_msg env "ses_c" (user_msg ~id:"msg_1" "one");
      callp env "session.fork" ~params:[ ("sessionID", "ses_c") ] ~body:"{}" ())

let () =
  case "move_basic" (fun env ->
      Project_id.script_table :=
        [ ("/tmp/shfix/proj", "proj1"); ("/tmp/shfix/proj/sub", "proj1") ];
      ignore (seed_session env ~id:"ses_a" ());
      callp env "session.move" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"directory":"/tmp/shfix/proj"}|} ();
      callp env "session.move" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"directory":"/tmp/shfix/proj/sub"}|} ();
      callp env "session.move" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"directory":"relative"}|} ();
      callp env "session.move" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"directory":"/tmp/shfix/plain/file.txt"}|} ();
      callp env "session.move" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"directory":"~/proj"}|} ();
      callp env "session.move" ~params:[ ("sessionID", "ses_a") ] ~body:"{}" ();
      callp env "session.move" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"directory":"/tmp/shfix/proj","delivery":"bogus"}|} ();
      callp env "session.move" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"directory":"/tmp/shfix/proj","delivery":null}|} ();
      callp env "session.move" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"directory":"  /tmp/shfix/proj2  "}|} ())

let () =
  case "move_children" (fun env ->
      ignore
        (seed_session env ~id:"ses_a" ~location:(loc "/tmp/shfix/proj") ());
      ignore
        (seed_session env ~id:"ses_c" ~parentID:"ses_a"
           ~location:(loc "/tmp/shfix/proj") ());
      ignore
        (seed_session env ~id:"ses_d" ~parentID:"ses_a"
           ~location:(loc "/tmp/shfix/proj2") ());
      ignore
        (seed_session env ~id:"ses_g" ~parentID:"ses_c"
           ~location:(loc "/tmp/shfix/proj") ());
      callp env "session.move" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"directory":"/tmp/shfix/proj2"}|} ())

let () =
  case "move_active" (fun env ->
      ignore
        (seed_session env ~id:"ses_a" ~location:(loc "/tmp/shfix/proj") ());
      ignore
        (seed_session env ~id:"ses_c" ~parentID:"ses_a"
           ~location:(loc "/tmp/shfix/proj") ());
      ignore
        (seed_session env ~id:"ses_x" ~location:(loc "/tmp/shfix/gone") ());
      mark_deep_active env "ses_a";
      mark_deep_active env "ses_x";
      callp env "session.move" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"directory":"/tmp/shfix/proj2","delivery":"queue"}|} ();
      callp env "session.move" ~params:[ ("sessionID", "ses_x") ]
        ~body:{|{"directory":"/tmp/shfix/proj"}|} ())

let () =
  case "compact_basic" (fun env ->
      ignore (seed_session env ~id:"ses_a" ());
      add_msg env "ses_a" (user_msg ~id:"msg_1" "one");
      add_msg env "ses_a" (user_msg ~id:"msg_2" "two");
      callp env "session.compact" ~params:[ ("sessionID", "ses_a") ] ~body:"{}"
        ();
      callp env "session.compact" ~params:[ ("sessionID", "ses_a") ] ~body:"{}"
        ();
      callp env "session.compact" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"id":"msg_c1"}|} ();
      callp env "session.compact" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"id":"msg_1"}|} ();
      ignore (seed_session env ~id:"ses_b" ());
      callp env "session.compact" ~params:[ ("sessionID", "ses_b") ]
        ~body:{|{"delivery":"queue"}|} ();
      callp env "session.compact" ~params:[ ("sessionID", "ses_b") ]
        ~body:{|{"id":"msg_1"}|} ();
      callp env "session.compact" ~params:[ ("sessionID", "ses_missing") ]
        ~body:"{}" ())

let () =
  case "revert_stage" (fun env ->
      attach_snapshot env
        [ Some "orig1"; Some "cur1" ]
        [
          Ok
            [
              fdiff "b.txt" "@@ -1 +1 @@" 1 1 Tool_edit.Modified;
              fdiff "c.txt" "@@ -0 +2 @@" 2 0 Tool_edit.Added;
            ];
        ];
      ignore (seed_session env ~id:"ses_a" ());
      add_msg env "ses_a" (user_msg ~id:"msg_1" "one");
      add_msg env "ses_a"
        (asst_msg ~id:"msg_2" ~time_completed:1700000005000L
           ~snapshot:(snap (Some "s1") (Some "e1") (Some [ "a.txt"; "b.txt" ]))
           [ text_part "r1" ]);
      add_msg env "ses_a" (user_msg ~id:"msg_3" "two");
      add_msg env "ses_a"
        (asst_msg ~id:"msg_4" ~time_completed:1700000009000L
           ~snapshot:(snap (Some "s2") (Some "e2") (Some [ "b.txt"; "c.txt" ]))
           [ text_part "r2" ]);
      add_msg env "ses_a" (user_msg ~id:"msg_5" "three");
      callp env "session.revert.stage" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"messageID":"msg_3"}|} ();
      callp env "session.revert.stage" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"messageID":"msg_1"}|} ();
      callp env "session.revert.stage" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"messageID":"msg_nope"}|} ();
      callp env "session.revert.stage" ~params:[ ("sessionID", "ses_a") ]
        ~body:"{}" ();
      callp env "session.revert.stage" ~params:[ ("sessionID", "ses_missing") ]
        ~body:{|{"messageID":"msg_1"}|} ())

let () =
  case "revert_stage_files_false" (fun env ->
      attach_snapshot env [ Some "orig1" ] [];
      ignore (seed_session env ~id:"ses_a" ());
      add_msg env "ses_a" (user_msg ~id:"msg_1" "one");
      add_msg env "ses_a"
        (asst_msg ~id:"msg_2" ~time_completed:1700000005000L
           ~snapshot:(snap (Some "s1") None (Some [ "a.txt" ]))
           [ text_part "r1" ]);
      callp env "session.revert.stage" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"messageID":"msg_1","files":false}|} ())

let () =
  case "revert_stage_no_service" (fun env ->
      ignore (seed_session env ~id:"ses_a" ());
      add_msg env "ses_a" (user_msg ~id:"msg_1" "one");
      add_msg env "ses_a"
        (asst_msg ~id:"msg_2" ~time_completed:1700000005000L
           ~snapshot:(snap (Some "s1") None (Some [ "a.txt" ]))
           [ text_part "r1" ]);
      callp env "session.revert.stage" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"messageID":"msg_1"}|} ())

let () =
  case "revert_clear_commit" (fun env ->
      attach_snapshot env
        [ Some "orig1"; Some "cur1" ]
        [ Ok [ fdiff "a.txt" "@@ -1 +1 @@" 1 1 Tool_edit.Modified ] ];
      ignore (seed_session env ~id:"ses_a" ());
      add_msg env "ses_a" (user_msg ~id:"msg_1" "one");
      add_msg env "ses_a"
        (asst_msg ~id:"msg_2" ~time_completed:1700000005000L
           ~snapshot:(snap (Some "s1") (Some "e1") (Some [ "a.txt" ]))
           [ text_part "r1" ]);
      add_msg env "ses_a" (user_msg ~id:"msg_3" "two");
      callp env "session.revert.stage" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"messageID":"msg_1"}|} ();
      ignore
        (Session_deep.admit env.deep ~session_id:"ses_a" ~id:"msg_keep"
           ~kind:"user" ~payload:(jobj [ ("text", jstr "keep") ])
           ~delivery:"steer" ~admitted_after:0);
      ignore
        (Session_deep.admit env.deep ~session_id:"ses_a" ~id:"msg_drop"
           ~kind:"user" ~payload:(jobj [ ("text", jstr "drop") ])
           ~delivery:"steer" ~admitted_after:2);
      callp env "session.revert.clear" ~params:[ ("sessionID", "ses_a") ] ();
      callp env "session.revert.commit" ~params:[ ("sessionID", "ses_a") ] ();
      callp env "session.revert.stage" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"messageID":"msg_3"}|} ();
      callp env "session.revert.commit" ~params:[ ("sessionID", "ses_a") ] ();
      callp env "session.revert.clear" ~params:[ ("sessionID", "ses_missing") ]
        ())

let () =
  case "revert_busy" (fun env ->
      ignore (seed_session env ~id:"ses_a" ());
      add_msg env "ses_a" (user_msg ~id:"msg_1" "one");
      mark_deep_active env "ses_a";
      callp env "session.revert.stage" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"messageID":"msg_1"}|} ();
      callp env "session.revert.clear" ~params:[ ("sessionID", "ses_a") ] ();
      callp env "session.revert.commit" ~params:[ ("sessionID", "ses_a") ] ())

let () =
  case "inbox_ops" (fun env ->
      ignore (seed_session env ~id:"ses_a" ());
      ignore (seed_session env ~id:"ses_b" ());
      callp env "session.prompt" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"id":"msg_i1","text":"first","resume":false}|} ();
      callp env "session.prompt" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"id":"msg_i2","text":"second","delivery":"queue","resume":false}|}
        ();
      callp env "session.inbox.list" ~params:[ ("sessionID", "ses_a") ] ();
      callp env "session.inbox.update"
        ~params:[ ("sessionID", "ses_a"); ("inboxID", "msg_i1") ]
        ~body:{|{"delivery":"queue"}|} ();
      callp env "session.inbox.update"
        ~params:[ ("sessionID", "ses_a"); ("inboxID", "msg_i1") ]
        ~body:{|{"delivery":"queue"}|} ();
      callp env "session.inbox.update"
        ~params:[ ("sessionID", "ses_a"); ("inboxID", "msg_i1") ] ~body:"{}" ();
      callp env "session.inbox.update"
        ~params:[ ("sessionID", "ses_b"); ("inboxID", "msg_i1") ]
        ~body:{|{"delivery":"steer"}|} ();
      callp env "session.inbox.update"
        ~params:[ ("sessionID", "ses_a"); ("inboxID", "msg_i1") ]
        ~body:{|{"delivery":"bogus"}|} ();
      callp env "session.inbox.cancel"
        ~params:[ ("sessionID", "ses_a"); ("inboxID", "msg_i2") ] ();
      callp env "session.inbox.cancel"
        ~params:[ ("sessionID", "ses_a"); ("inboxID", "msg_i2") ] ();
      callp env "session.inbox.cancel" ~params:[ ("sessionID", "ses_a") ] ();
      callp env "session.inbox.list" ~params:[ ("sessionID", "ses_missing") ]
        ())

let () =
  case "form_create_list" (fun env ->
      ignore (seed_session env ~id:"ses_a" ());
      ignore (seed_session env ~id:"ses_b" ());
      callp env "session.form.create" ~params:[ ("sessionID", "ses_a") ]
        ~body:
          {|{"title":"Survey","fields":[{"key":"name","type":"string","required":true},{"key":"age","type":"integer"}]}|}
        ();
      callp env "session.form.create" ~params:[ ("sessionID", "ses_a") ]
        ~body:
          {|{"id":"frm_custom","title":"Second","metadata":{"src":"test"},"fields":[{"key":"ok","type":"boolean"}]}|}
        ();
      callp env "session.form.create" ~params:[ ("sessionID", "ses_a") ]
        ~body:
          {|{"id":"frm_custom","title":"Dup","fields":[{"key":"ok","type":"boolean"}]}|}
        ();
      callp env "session.form.list" ~params:[ ("sessionID", "ses_a") ] ();
      callp env "session.form.list" ~params:[ ("sessionID", "ses_b") ] ();
      callp env "form.list" ();
      callp env "session.form.get"
        ~params:[ ("sessionID", "ses_a"); ("formID", "frm_custom") ] ();
      callp env "session.form.get"
        ~params:[ ("sessionID", "ses_b"); ("formID", "frm_custom") ] ();
      callp env "session.form.get"
        ~params:[ ("sessionID", "ses_a"); ("formID", "frm_nope") ] ();
      callp env "session.form.get"
        ~params:[ ("sessionID", "ses_missing"); ("formID", "frm_custom") ] ();
      callp env "session.form.create" ~params:[ ("sessionID", "ses_missing") ]
        ~body:{|{"title":"T","fields":[{"key":"a","type":"string"}]}|} ())

let () =
  case "form_create_invalid" (fun env ->
      ignore (seed_session env ~id:"ses_a" ());
      let create body =
        callp env "session.form.create" ~params:[ ("sessionID", "ses_a") ]
          ~body ()
      in
      create {|{"title":"T","fields":[]}|};
      create
        {|{"title":"T","fields":[{"key":"a","type":"string"},{"key":"a","type":"string"}]}|};
      create {|{"title":"T","fields":[{"type":"string"}]}|};
      create
        {|{"title":"T","fields":[{"key":"a","type":"string","when":[{"key":"b","op":"eq","value":"x"}]},{"key":"b","type":"string"}]}|};
      create
        {|{"title":"T","fields":[{"key":"b","type":"boolean"},{"key":"a","type":"string","when":[{"key":"b","op":"eq","value":"x"}]}]}|};
      create
        {|{"title":"T","fields":[{"key":"n","type":"number"},{"key":"a","type":"string","when":[{"key":"n","op":"eq","value":"x"}]}]}|};
      create
        {|{"title":"T","fields":[{"key":"s","type":"string","options":[{"value":"x","label":"X"}]},{"key":"a","type":"string","when":[{"key":"s","op":"eq","value":"y"}]}]}|};
      create
        {|{"title":"T","fields":[{"key":"ext","type":"external","url":"https://example.com"},{"key":"a","type":"string","when":[{"key":"ext","op":"eq","value":true}]}]}|};
      create {|{"fields":[{"key":"a","type":"string"}]}|})

let () =
  case "form_reply" (fun env ->
      ignore (seed_session env ~id:"ses_a" ());
      callp env "session.form.create" ~params:[ ("sessionID", "ses_a") ]
        ~body:
          {|{"id":"frm_1","title":"T","fields":[{"key":"name","type":"string","required":true,"minLength":2,"maxLength":4},{"key":"age","type":"integer","minimum":0,"maximum":150},{"key":"ok","type":"boolean"},{"key":"tags","type":"multiselect","options":[{"value":"x","label":"X"},{"value":"y","label":"Y"}],"minItems":1,"maxItems":2}]}|}
        ();
      let reply body =
        callp env "session.form.reply"
          ~params:[ ("sessionID", "ses_a"); ("formID", "frm_1") ] ~body ()
      in
      reply {|{"answer":{"age":3}}|};
      reply {|{"answer":{"name":"a","age":3}}|};
      reply {|{"answer":{"name":"abcde","age":3}}|};
      reply {|{"answer":{"name":"ab","age":-1}}|};
      reply {|{"answer":{"name":"ab","age":151}}|};
      reply {|{"answer":{"name":"ab","age":2.5}}|};
      reply {|{"answer":{"name":"ab","age":"3"}}|};
      reply {|{"answer":{"name":"ab","ok":"yes"}}|};
      reply {|{"answer":{"name":"ab","tags":[]}}|};
      reply {|{"answer":{"name":"ab","tags":["x","y","x"]}}|};
      reply {|{"answer":{"name":"ab","tags":["z"]}}|};
      reply {|{"answer":{"name":"ab","bogus":1}}|};
      reply {|{"answer":{"name":"ab","age":3,"ok":true,"tags":["x"]}}|};
      reply {|{"answer":{"name":"ab"}}|};
      callp env "session.form.get"
        ~params:[ ("sessionID", "ses_a"); ("formID", "frm_1") ] ())

let () =
  case "form_reply_formats" (fun env ->
      ignore (seed_session env ~id:"ses_a" ());
      callp env "session.form.create" ~params:[ ("sessionID", "ses_a") ]
        ~body:
          {|{"id":"frm_1","title":"T","fields":[{"key":"email","type":"string","format":"email"},{"key":"uri","type":"string","format":"uri"},{"key":"date","type":"string","format":"date"},{"key":"dt","type":"string","format":"date-time"},{"key":"code","type":"string","pattern":"^[a-z]+$"},{"key":"bad","type":"string","pattern":"["}]}|}
        ();
      let reply body =
        callp env "session.form.reply"
          ~params:[ ("sessionID", "ses_a"); ("formID", "frm_1") ] ~body ()
      in
      reply {|{"answer":{"email":"not-an-email"}}|};
      reply {|{"answer":{"email":"a@b"}}|};
      reply {|{"answer":{"uri":"no scheme"}}|};
      reply {|{"answer":{"date":"2023-02-29"}}|};
      reply {|{"answer":{"date":"2023-2-09"}}|};
      reply {|{"answer":{"dt":"2023-01-01"}}|};
      reply {|{"answer":{"code":"ABC"}}|};
      reply {|{"answer":{"bad":"x"}}|};
      reply
        {|{"answer":{"email":"a@b.co","uri":"https://x.y/z","date":"2024-02-29","dt":"2024-02-29T10:00:00","code":"abc"}}|})

let () =
  case "form_reply_when" (fun env ->
      ignore (seed_session env ~id:"ses_a" ());
      callp env "session.form.create" ~params:[ ("sessionID", "ses_a") ]
        ~body:
          {|{"id":"frm_1","title":"T","fields":[{"key":"kind","type":"string","options":[{"value":"a","label":"A"},{"value":"b","label":"B"}]},{"key":"detail","type":"string","required":true,"when":[{"key":"kind","op":"eq","value":"a"}]},{"key":"ext","type":"external","url":"https://example.com"}]}|}
        ();
      let reply body =
        callp env "session.form.reply"
          ~params:[ ("sessionID", "ses_a"); ("formID", "frm_1") ] ~body ()
      in
      reply {|{"answer":{"kind":"b"}}|};
      reply {|{"answer":{"kind":"a"}}|};
      reply {|{"answer":{"kind":"b","detail":"x"}}|};
      reply {|{"answer":{"kind":"a","detail":"x","ext":false}}|};
      reply {|{"answer":{"kind":"a","detail":"x","ext":true}}|};
      callp env "session.form.get"
        ~params:[ ("sessionID", "ses_a"); ("formID", "frm_1") ] ())

let () =
  case "form_cancel" (fun env ->
      ignore (seed_session env ~id:"ses_a" ());
      callp env "session.form.create" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"id":"frm_1","title":"T","fields":[{"key":"a","type":"string"}]}|}
        ();
      callp env "session.form.create" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"id":"frm_2","title":"T","fields":[{"key":"a","type":"string"}]}|}
        ();
      callp env "session.form.cancel"
        ~params:[ ("sessionID", "ses_a"); ("formID", "frm_1") ]
        ~query:[ ("message", "no thanks") ] ();
      callp env "session.form.cancel"
        ~params:[ ("sessionID", "ses_a"); ("formID", "frm_1") ] ();
      callp env "session.form.cancel"
        ~params:[ ("sessionID", "ses_a"); ("formID", "frm_2") ] ();
      callp env "session.form.reply"
        ~params:[ ("sessionID", "ses_a"); ("formID", "frm_2") ]
        ~body:{|{"answer":{"a":"x"}}|} ();
      callp env "session.form.get"
        ~params:[ ("sessionID", "ses_a"); ("formID", "frm_1") ] ();
      callp env "session.form.get"
        ~params:[ ("sessionID", "ses_a"); ("formID", "frm_2") ] ();
      callp env "session.form.list" ~params:[ ("sessionID", "ses_a") ] ())

let build_agent =
  jobj
    [
      ("id", jstr "build");
      ( "permissions",
        jarr
          [
            jobj
              [
                ("action", jstr "read"); ("resource", jstr "*");
                ("effect", jstr "allow");
              ];
            jobj
              [
                ("action", jstr "edit"); ("resource", jstr "*");
                ("effect", jstr "deny");
              ];
            jobj
              [
                ("action", jstr "bash"); ("resource", jstr "*");
                ("effect", jstr "ask");
              ];
          ] );
    ]

let () =
  case_env "permission_create"
    (fun () -> fresh ~agents:[ build_agent ] ())
    (fun env ->
      ignore (seed_session env ~id:"ses_a" ());
      let create body =
        callp env "session.permission.create"
          ~params:[ ("sessionID", "ses_a") ] ~body ()
      in
      create {|{"action":"read","resources":["a.txt"]}|};
      create {|{"action":"edit","resources":["a.txt"]}|};
      create {|{"action":"bash","resources":["ls -la"]}|};
      create {|{"action":"webfetch","resources":["https://x.y"]}|};
      create {|{"resources":["a.txt"]}|};
      callp env "session.permission.list" ~params:[ ("sessionID", "ses_a") ] ();
      callp env "session.permission.get"
        ~params:
          [ ("sessionID", "ses_a"); ("requestID", "per_00000000000000000000000003") ]
        ();
      callp env "session.permission.get"
        ~params:[ ("sessionID", "ses_a"); ("requestID", "per_nope") ] ())

let () =
  case_env "permission_session_rules"
    (fun () -> fresh ~agents:[ build_agent ] ())
    (fun env ->
      ignore
        (seed_session env ~id:"ses_a"
           ~permissions:
             (jarr
                [
                     jobj
                       [
                         ("action", jstr "read");
                         ("resource", jstr "/tmp/*");
                         ("effect", jstr "deny");
                       ];
                     jobj
                       [
                         ("action", jstr "bash");
                         ("resource", jstr "ls *");
                         ("effect", jstr "allow");
                       ];
                ])
           ());
      let create body =
        callp env "session.permission.create"
          ~params:[ ("sessionID", "ses_a") ] ~body ()
      in
      create {|{"action":"read","resources":["/tmp/x.txt"]}|};
      create {|{"action":"read","resources":["/etc/x.txt"]}|};
      create {|{"action":"bash","resources":["ls -la"]}|};
      create {|{"action":"bash","resources":["rm -rf /"]}|})

let () =
  case_env "permission_saved_managed"
    (fun () -> fresh ~agents:[ build_agent ] ~project_id:"proj1" ())
    (fun env ->
      ignore (seed_session env ~id:"ses_a" ());
      seed_saved
        [
          jobj
            [
              ("projectID", jstr "proj1"); ("action", jstr "bash");
              ("resource", jstr "ls *");
            ];
          jobj
            [
              ("projectID", jstr "other"); ("action", jstr "bash");
              ("resource", jstr "rm *");
            ];
        ];
      let create body =
        callp env "session.permission.create"
          ~params:[ ("sessionID", "ses_a") ] ~body ()
      in
      create {|{"action":"bash","resources":["ls -la"]}|};
      create {|{"action":"bash","resources":["rm -rf /"]}|};
      set_policies
        [
          jobj
            [
              ("action", jstr "tool.use"); ("resource", jstr "bash");
              ("effect", jstr "deny"); ("message", jstr "No bash");
            ];
        ];
      create {|{"action":"bash","resources":["ls -la"]}|};
      set_policies
        [
          jobj
            [
              ("action", jstr "experimental.tool.auto");
              ("resource", jstr "bash"); ("effect", jstr "deny");
            ];
        ];
      create {|{"action":"bash","resources":["ls -la"],"save":["ls *"]}|};
      callp env "session.permission.list" ~params:[ ("sessionID", "ses_a") ] ();
      set_policies
        [
          jobj
            [
              ("action", jstr "experimental.permission.save");
              ("resource", jstr "bash:ls *"); ("effect", jstr "deny");
            ];
        ];
      create {|{"action":"bash","resources":["ls -la"],"save":["ls *"]}|};
      callp env "session.permission.list" ~params:[ ("sessionID", "ses_a") ] ())

let () =
  case_env "permission_metadata"
    (fun () -> fresh ~agents:[ build_agent ] ())
    (fun env ->
      ignore (seed_session env ~id:"ses_a" ());
      let create body =
        callp env "session.permission.create"
          ~params:[ ("sessionID", "ses_a") ] ~body ()
      in
      create
        {|{"id":"per_custom","action":"webfetch","resources":["https://x.y"],"metadata":{"timeout":"5","command":"curl"}}|};
      create
        {|{"id":"per_custom","action":"webfetch","resources":["https://x.y"]}|};
      create
        {|{"action":"edit","resources":["a.txt"],"source":{"type":"tool","messageID":"msg_1","id":"call1"},"metadata":{"files":[{"file":"a.txt","patch":"@@","additions":1,"deletions":0,"status":"modified"}]}}|};
      callp env "session.permission.list" ~params:[ ("sessionID", "ses_a") ] ())

let () =
  case_env "permission_reply"
    (fun () -> fresh ~agents:[ build_agent ] ())
    (fun env ->
      ignore (seed_session env ~id:"ses_a" ());
      ignore (seed_session env ~id:"ses_b" ());
      let create sid body =
        callp env "session.permission.create" ~params:[ ("sessionID", sid) ]
          ~body ()
      in
      create "ses_a"
        {|{"id":"per_1","action":"bash","resources":["a.txt"],"save":["*.txt"]}|};
      create "ses_a" {|{"id":"per_2","action":"bash","resources":["b.txt"]}|};
      create "ses_b" {|{"id":"per_3","action":"bash","resources":["c.txt"]}|};
      callp env "session.permission.reply"
        ~params:[ ("sessionID", "ses_a"); ("requestID", "per_1") ]
        ~body:{|{"decision":"always"}|} ();
      callp env "session.permission.list" ~params:[ ("sessionID", "ses_a") ] ();
      callp env "session.permission.list" ~params:[ ("sessionID", "ses_b") ] ();
      create "ses_a"
        {|{"id":"per_4","action":"bash","resources":["d.txt"],"source":{"type":"tool","messageID":"msg_9","id":"c1"}}|};
      create "ses_a"
        {|{"id":"per_5","action":"bash","resources":["e.txt"],"source":{"type":"tool","messageID":"msg_9","id":"c2"}}|};
      callp env "session.permission.reply"
        ~params:[ ("sessionID", "ses_a"); ("requestID", "per_4") ]
        ~body:{|{"decision":"reject","message":"no"}|} ();
      callp env "session.permission.list" ~params:[ ("sessionID", "ses_a") ] ();
      callp env "session.permission.reply"
        ~params:[ ("sessionID", "ses_b"); ("requestID", "per_3") ]
        ~body:{|{"decision":"once"}|} ();
      callp env "session.permission.reply"
        ~params:[ ("sessionID", "ses_b"); ("requestID", "per_3") ]
        ~body:{|{"decision":"once"}|} ();
      callp env "session.permission.reply"
        ~params:[ ("sessionID", "ses_a"); ("requestID", "per_nope") ]
        ~body:{|{"decision":"bogus"}|} ();
      callp env "session.permission.reply"
        ~params:[ ("requestID", "per_3") ] ~body:{|{"decision":"once"}|} ();
      callp env "session.permission.reply"
        ~params:[ ("sessionID", "bogus"); ("requestID", "per_3") ]
        ~body:{|{"decision":"once"}|} ())

let () =
  case "active_interrupt_wait" (fun env ->
      ignore (seed_session env ~id:"ses_a" ());
      ignore (seed_session env ~id:"ses_b" ());
      ignore (seed_session env ~id:"ses_c" ());
      callp env "session.form.create" ~params:[ ("sessionID", "ses_a") ]
        ~body:{|{"id":"frm_1","title":"T","fields":[{"key":"a","type":"string"}]}|}
        ();
      mark_exec_active "ses_a";
      mark_deep_active env "ses_b";
      callp env "session.active" ();
      callp env "session.interrupt" ~params:[ ("sessionID", "ses_a") ] ();
      callp env "session.interrupt" ~params:[ ("sessionID", "ses_b") ]
        ~query:[ ("resume", "false") ] ();
      callp env "session.interrupt" ~params:[ ("sessionID", "ses_c") ] ();
      callp env "session.interrupt" ~params:[ ("sessionID", "ses_a") ]
        ~query:[ ("resume", "maybe") ] ();
      callp env "experimental.session.wait" ~params:[ ("sessionID", "ses_a") ]
        ();
      callp env "experimental.session.wait"
        ~params:[ ("sessionID", "ses_missing") ] ();
      callp env "session.active" ())

let () =
  case "closed_session" (fun env ->
      ignore (seed_closed env);
      callp env "session.prompt" ~params:[ ("sessionID", "ses_closed") ]
        ~body:{|{"text":"hi"}|} ();
      callp env "session.compact" ~params:[ ("sessionID", "ses_closed") ]
        ~body:"{}" ();
      Codemode_agents_wire.mark_stopping "ses_closed";
      ignore (seed_session env ~id:"ses_stop" ());
      Codemode_agents_wire.mark_stopping "ses_stop";
      callp env "session.prompt" ~params:[ ("sessionID", "ses_stop") ]
        ~body:{|{"text":"hi"}|} ();
      Codemode_agents_wire.unmark_stopping "ses_stop";
      callp env "session.prompt" ~params:[ ("sessionID", "ses_stop") ]
        ~body:{|{"text":"hi"}|} ())

let () = out "DONE"
