(* Differential oracle for lib/tool_task.ml. Compiles the real
   json.ml, model_ref.ml and tool_task.ml against stub
   Message/Session/Session_store/Agent/Permission modules with
   deterministic id/clock counters. *)

let scenario name = Printf.printf "== %s\n%!" name

let dump_str s = Printf.sprintf "%S" s

let dump_opt = function None -> "~" | Some s -> dump_str s

let dump_bool b = if b then "1" else "0"

let jparse s =
  match Json.parse s with Ok v -> v | Error e -> failwith "jparse"

let dump_json j = Json.to_string j

let dump_model_ref (r : Message.model_ref) =
  Printf.sprintf "%s/%s#%s" r.providerID r.id (dump_opt r.variant)

let dump_model_opt = function None -> "~" | Some r -> dump_model_ref r

let dump_agent_model (r : Model_ref.t) =
  Printf.sprintf "%s/%s#%s" r.provider_id r.model_id (dump_opt r.variant)

let dump_issues issues =
  String.concat ";"
    (List.map (fun (p, m) -> dump_str p ^ ":" ^ dump_str m) issues)

let dump_failure (f : Tool_task.failure) =
  Printf.printf "failure type=%s msg=%s\n" f.type_ (dump_str f.message)

let dump_session (s : Session.t) =
  Printf.printf
    "session id=%s parent=%s agent=%s model=%s title=%s created=%Ld updated=%Ld msgs=[%s]\n"
    s.id (dump_opt s.parentID) (dump_opt s.agent) (dump_model_opt s.model)
    (dump_opt s.title) s.time_created s.time_updated
    (String.concat ";"
       (List.map
          (fun m -> Message.id m ^ ":" ^ dump_str (Message.text_of m))
          (Session.history s)))

let dump_store store ids =
  List.iter
    (fun id ->
      match Session_store.get store id with
      | Some s -> dump_session s
      | None -> Printf.printf "session id=%s missing\n" id)
    ids

let dump_perm_req (r : Tool_task.permission_request) =
  Printf.printf "permreq action=%s resources=[%s] save=%s\n" r.action
    (String.concat "," (List.map dump_str r.resources))
    (match r.save with
     | None -> "~"
     | Some xs -> "[" ^ String.concat "," (List.map dump_str xs) ^ "]")

(* ---------- S0: top-level field helpers ---------- *)

let s0 () =
  scenario "field_helpers";
  let j = jparse {|{"a":"x","b":5,"c":null}|} in
  let show label = function
    | Ok v -> Printf.printf "%s ok %s\n" label (dump_str v)
    | Error e -> Printf.printf "%s err %s\n" label (dump_str e)
  in
  show "sf_a" (Tool_task.string_field "a" j);
  show "sf_b" (Tool_task.string_field "b" j);
  show "sf_c" (Tool_task.string_field "c" j);
  show "sf_missing" (Tool_task.string_field "zz" j);
  show "sf_nonobj" (Tool_task.string_field "a" (jparse "[1]"));
  let showo label = function
    | Ok v -> Printf.printf "%s ok %s\n" label (dump_opt v)
    | Error e -> Printf.printf "%s err %s\n" label (dump_str e)
  in
  showo "osf_a" (Tool_task.optional_string_field "a" j);
  showo "osf_b" (Tool_task.optional_string_field "b" j);
  showo "osf_missing" (Tool_task.optional_string_field "zz" j);
  showo "osf_nonobj" (Tool_task.optional_string_field "a" (jparse "\"s\""));
  Printf.printf "failure %s %s\n"
    (Tool_task.failure "m").type_ (Tool_task.failure ~type_:"x.y" "m").type_;
  Printf.printf "unknown %s\n" (Tool_task.unknown_failure "m").type_

(* ---------- S1: subagent pure surface ---------- *)

let s1 () =
  scenario "subagent_pure";
  Printf.printf "name=%s id=%s codemode=%s depth=%d\n" Tool_task.Subagent.name
    Tool_task.Subagent.id
    (dump_bool Tool_task.Subagent.codemode)
    Tool_task.Subagent.default_depth_limit;
  List.iter
    (fun (k, v) -> Printf.printf "fd %s %s\n" k (dump_str v))
    Tool_task.Subagent.field_descriptions;
  List.iter
    (fun (wait, join) ->
      Printf.printf "desc wait=%s join=%s %s\n" (dump_bool wait)
        (dump_bool join)
        (dump_str (Tool_task.Subagent.description ~wait ~join ())))
    [ (false, false); (true, false); (false, true); (true, true) ];
  List.iter
    (fun (wait, join) ->
      let o = Tool_task.Subagent.background_result ~wait ~join "ses_x" in
      Printf.printf "bg wait=%s join=%s sid=%s status=%s out=%s\n"
        (dump_bool wait) (dump_bool join) o.session_id o.status
        (dump_str o.output))
    [ (false, false); (true, false); (false, true); (true, true) ];
  let dump_input label (i : Tool_task.Subagent.input) =
    Printf.printf "%s agent=%s desc=%s prompt=%s model=%s sid=%s\n" label
      (dump_str i.agent) (dump_str i.description) (dump_str i.prompt)
      (dump_opt i.model) (dump_opt i.session_id)
  in
  dump_input "norm_empty"
    (Tool_task.Subagent.normalize_input
       { agent = "a"; description = "d"; prompt = "p"; model = Some ""; session_id = Some "" });
  dump_input "norm_keep"
    (Tool_task.Subagent.normalize_input
       { agent = "a"; description = "d"; prompt = "p"; model = Some "m"; session_id = Some "ses_1" });
  dump_input "norm_none"
    (Tool_task.Subagent.normalize_input
       { agent = "a"; description = "d"; prompt = "p"; model = None; session_id = None });
  let depth label json =
    Printf.printf "depth %s %d\n" label
      (Tool_task.Subagent.depth_limit_of_experimental
         (Option.map jparse json))
  in
  depth "none" None;
  depth "null" (Some "null");
  depth "arr" (Some "[1]");
  depth "missing" (Some {|{"other":1}|});
  depth "zero" (Some {|{"subagent_depth":0}|});
  depth "two" (Some {|{"subagent_depth":2}|});
  depth "neg" (Some {|{"subagent_depth":-1}|});
  depth "frac" (Some {|{"subagent_depth":2.5}|});
  depth "floatint" (Some {|{"subagent_depth":3.0}|});
  depth "str" (Some {|{"subagent_depth":"3"}|});
  depth "exp" (Some {|{"subagent_depth":1e3}|});
  depth "bool" (Some {|{"subagent_depth":true}|});
  depth "max53m1" (Some {|{"subagent_depth":9007199254740991}|});
  depth "max53" (Some {|{"subagent_depth":9007199254740992}|});
  depth "huge" (Some {|{"subagent_depth":1e999}|});
  depth "tiny" (Some {|{"subagent_depth":0.5}|});
  depth "negzero" (Some {|{"subagent_depth":-0}|})

let validate_case label json =
  scenario ("sub_validate_" ^ label);
  match Tool_task.Subagent.validate (jparse json) with
  | Ok i ->
      Printf.printf "ok agent=%s desc=%s prompt=%s model=%s sid=%s\n"
        (dump_str i.agent) (dump_str i.description) (dump_str i.prompt)
        (dump_opt i.model) (dump_opt i.session_id)
  | Error issues -> Printf.printf "err [%s]\n" (dump_issues issues)

let input_case label json =
  scenario ("sub_input_" ^ label);
  match Tool_task.Subagent.input_of_json (jparse json) with
  | Ok i -> Printf.printf "ok agent=%s\n" (dump_str i.agent)
  | Error e -> Printf.printf "err %s\n" (dump_str e)

let s1_validate () =
  validate_case "full"
    {|{"agent":"a","description":"d","prompt":"p","model":"m","sessionID":"ses_1"}|};
  validate_case "minimal" {|{"agent":"a","description":"d","prompt":"p"}|};
  validate_case "empty_obj" {|{}|};
  validate_case "nonstring"
    {|{"agent":1,"description":true,"prompt":null,"model":5,"sessionID":6}|};
  validate_case "empty_model_sid"
    {|{"agent":"a","description":"d","prompt":"p","model":"","sessionID":""}|};
  validate_case "sid_bad"
    {|{"agent":"a","description":"d","prompt":"p","sessionID":"abc"}|};
  validate_case "sid_short"
    {|{"agent":"a","description":"d","prompt":"p","sessionID":"se"}|};
  validate_case "sid_ses"
    {|{"agent":"a","description":"d","prompt":"p","sessionID":"ses"}|};
  validate_case "sid_case"
    {|{"agent":"a","description":"d","prompt":"p","sessionID":"SES_1"}|};
  validate_case "root_arr" {|[1,2]|};
  validate_case "root_str" {|"x"|};
  validate_case "root_null" {|null|};
  validate_case "extra" {|{"agent":"a","description":"d","prompt":"p","zzz":1}|};
  input_case "ok" {|{"agent":"a","description":"d","prompt":"p"}|};
  input_case "first_issue" {|{"description":1}|};
  input_case "root" {|42|};
  scenario "sub_output_json";
  Printf.printf "%s\n"
    (dump_json
       (Tool_task.Subagent.output_to_json
          { session_id = "ses_1"; status = "running"; output = "hi \"x\"" }))

(* ---------- S2: available_description ---------- *)

let mk_agent ?(mode = Agent.Subagent) ?(hidden = false) ?description ?model
    ?(permissions = []) id name : Agent.info =
  { id; name; model; description; mode; hidden; permissions }

let rule action resource effect : Permission.rule = { action; resource; effect }

let s2 () =
  let selected =
    mk_agent ~mode:Agent.Primary
      ~permissions:
        [
          rule "subagent" "denied1" Permission.Deny;
          rule "subagent" "wild-*" Permission.Deny;
          rule "subagent" "wild-ok" Permission.Allow;
          rule "*" "star-denied" Permission.Deny;
          rule "other" "x" Permission.Deny;
        ]
      "build" "Build"
  in
  let registry : Agent.registry =
    {
      agents =
        [
          selected;
          mk_agent ~mode:Agent.Primary "prim" "Prim";
          mk_agent ~hidden:true "hid" "Hid";
          mk_agent "denied1" "Denied";
          mk_agent "wild-1" "Wild1";
          mk_agent ~description:"Does wild things" "wild-ok" "WildOk";
          mk_agent "star-denied" "Star";
          mk_agent ~description:"Zeta agent" "zeta" "Zeta";
          mk_agent ~mode:Agent.All "alpha" "Alpha";
          mk_agent ~description:"first dup" "dup" "Dup1";
          mk_agent ~description:"second dup" "dup" "Dup2";
        ];
      default = Some "build";
    }
  in
  scenario "available_mixed";
  Printf.printf "%s\n"
    (dump_str
       (Tool_task.Subagent.available_description ~registry ~selected
          "BASE DESC"));
  scenario "available_none";
  let registry2 : Agent.registry =
    { agents = [ selected ]; default = None }
  in
  Printf.printf "%s\n"
    (dump_str
       (Tool_task.Subagent.available_description ~registry:registry2
          ~selected "BASE DESC"));
  scenario "available_wildcards";
  let sel2 =
    mk_agent ~mode:Agent.Primary
      ~permissions:
        [
          rule "subagent" "a?c" Permission.Deny;
          rule "subagent" "sp *" Permission.Deny;
          rule "subagent" "back\\slash" Permission.Deny;
          rule "Subagent" "case1" Permission.Deny;
          rule "subagent" "CASE2" Permission.Deny;
          rule "subagent" "*" Permission.Allow;
          rule "subagent" "late" Permission.Deny;
        ]
      "build" "Build"
  in
  let registry3 : Agent.registry =
    {
      agents =
        [
          sel2;
          mk_agent "abc" "Abc";
          mk_agent "ac" "Ac";
          mk_agent "sp" "Sp";
          mk_agent "sp x" "SpX";
          mk_agent "back/slash" "Bs";
          mk_agent "case1" "Case1";
          mk_agent "case2" "Case2";
          mk_agent "late" "Late";
          mk_agent "early" "Early";
        ];
      default = None;
    }
  in
  Printf.printf "%s\n"
    (dump_str
       (Tool_task.Subagent.available_description ~registry:registry3
          ~selected:sel2 "D"));
  scenario "perm_request_sub";
  dump_perm_req (Tool_task.Subagent.permission_request (mk_agent "ag1" "Ag1"))

(* ---------- S3: depth_reached / inherited_model ---------- *)

let s3 () =
  scenario "depth_reached";
  let store = Session_store.create_store () in
  let mk id parent =
    ignore
      (Session_store.create store ~id ?parentID:parent ())
  in
  mk "ses_root" None;
  mk "ses_c1" (Some "ses_root");
  mk "ses_c2" (Some "ses_c1");
  mk "ses_c3" (Some "ses_c2");
  ignore
    (Session_store.put store
       (Session.create ~parentID:"ses_ghost" "ses_orphan"));
  let get id = Option.get (Session_store.get store id) in
  let show label limit id =
    Printf.printf "%s limit=%d %s\n" label limit
      (match Tool_task.Subagent.depth_reached ~store ~limit (get id) with
       | None -> "none"
       | Some n -> "some " ^ string_of_int n)
  in
  show "root_l2" 2 "ses_root";
  show "c1_l2" 2 "ses_c1";
  show "c2_l2" 2 "ses_c2";
  show "c3_l2" 2 "ses_c3";
  show "c1_l1" 1 "ses_c1";
  show "root_l0" 0 "ses_root";
  show "c3_l0" 0 "ses_c3";
  show "orphan_l2" 2 "ses_orphan";
  show "c3_l5" 5 "ses_c3";
  scenario "inherited_model";
  let with_model m =
    let s = Session.create "ses_tmp" in
    s.Session.model <- m;
    Tool_task.Subagent.inherited_model s
  in
  let mr providerID id variant : Message.model_ref =
    { providerID; id; variant }
  in
  Printf.printf "none %s\n" (dump_model_opt (with_model None));
  Printf.printf "openai_persistent %s\n"
    (dump_model_opt (with_model (Some (mr "openai" "gpt" (Some "persistent")))));
  Printf.printf "openai_other %s\n"
    (dump_model_opt (with_model (Some (mr "openai" "gpt" (Some "fast")))));
  Printf.printf "openai_none %s\n"
    (dump_model_opt (with_model (Some (mr "openai" "gpt" None))));
  Printf.printf "other_persistent %s\n"
    (dump_model_opt (with_model (Some (mr "anthropic" "cl" (Some "persistent")))));
  Printf.printf "model_ref_of_agent %s\n"
    (dump_model_ref
       (Tool_task.Subagent.model_ref_of_agent
          { provider_id = "p"; model_id = "m/x"; variant = Some "v" }))

(* ---------- S4: subagent execute ---------- *)

type exec_script = {
  authorize_ok : bool;
  running : string list;
  admit_ok : bool;
  switch_kind : [ `Default | `Ok | `Fail ];
  create_kind : [ `Default | `Folder of string | `Other | `Id of string ];
  resolve_kind : [ `Default | `Fail of string ];
}

let default_script =
  {
    authorize_ok = true;
    running = [];
    admit_ok = true;
    switch_kind = `Default;
    create_kind = `Default;
    resolve_kind = `Default;
  }

let exec_case label ?(script = default_script) ?depth_limit ?wait ?join
    ~setup (input : Tool_task.Subagent.input) =
  scenario ("exec_" ^ label);
  let store = Session_store.create_store () in
  let agents, parent_id, ids = setup store in
  let authorize req =
    dump_perm_req req;
    script.authorize_ok
  in
  let on_progress id = Printf.printf "progress %s\n" id in
  let admit (a : Tool_task.Subagent.prompt_admission) =
    Printf.printf "admit sid=%s resume=%s text=%s\n" a.session_id
      (match a.resume with
       | None -> "~"
       | Some b -> dump_bool b)
      (dump_str a.text);
    if script.admit_ok then Ok () else Error "admit boom"
  in
  let start_job (r : Tool_task.Subagent.recovery) =
    Printf.printf "job parent=%s child=%s agent=%s desc=%s\n"
      r.parent_session_id r.child_session_id r.agent (dump_str r.description)
  in
  let resolve_model s =
    match script.resolve_kind with
    | `Default -> Result.map Tool_task.Subagent.model_ref_of_agent (Model_ref.parse s)
    | `Fail msg -> Error msg
  in
  let switch =
    match script.switch_kind with
    | `Default -> None
    | `Ok ->
        Some
          (fun (session : Session.t) ~agent_id ~model ->
            Printf.printf "switch sid=%s agent=%s model=%s\n" session.id
              agent_id (dump_model_opt model);
            Ok ())
    | `Fail ->
        Some
          (fun (session : Session.t) ~agent_id ~model ->
            Printf.printf "switch sid=%s agent=%s model=%s\n" session.id
              agent_id (dump_model_opt model);
            Error "switch boom")
  in
  let create_child =
    match script.create_kind with
    | `Default -> None
    | `Folder msg -> Some (fun () -> Error (`Folder_not_found msg))
    | `Other -> Some (fun () -> Error (`Other ""))
    | `Id id ->
        Some
          (fun () ->
            Session_store.create store ~id ~parentID:parent_id
              ~agent:input.Tool_task.Subagent.agent ~title:"custom" ()
            |> Result.map_error (fun _ -> `Other ""))
  in
  let result =
    Tool_task.Subagent.execute_typed ~store ~agents ~authorize
      ~parent_session_id:parent_id ?depth_limit ?wait ?join ~resolve_model
      ~is_running:(fun id -> List.mem id script.running)
      ~on_progress ~admit ~start_job ?switch ?create_child input
  in
  (match result with
   | Ok r ->
       Printf.printf "ok sid=%s status=%s\n" r.output.session_id
         r.output.status;
       Printf.printf "content %s\n" (dump_str r.content);
       Printf.printf "metadata %s\n" (dump_json r.metadata)
   | Error f -> dump_failure f);
  dump_store store ids

let base_agents : Agent.registry =
  {
    agents =
      [
        mk_agent ~mode:Agent.Primary "build" "Build";
        mk_agent "explore" "Explore";
        mk_agent
          ~model:{ provider_id = "anthropic"; model_id = "claude"; variant = Some "fast" }
          "coder" "Coder";
      ];
    default = Some "build";
  }

let setup_parent ?model () store =
  ignore
    (Session_store.create store ~id:"ses_parent" ?model ~agent:"build" ());
  (base_agents, "ses_parent", [ "ses_parent" ])

let input_new : Tool_task.Subagent.input =
  { agent = "explore"; description = "find things"; prompt = "go find"; model = None; session_id = None }

let s4 () =
  exec_case "parent_missing"
    ~setup:(fun _store -> (base_agents, "ses_ghost", []))
    input_new;
  exec_case "depth_reached" ~depth_limit:1
    ~setup:(fun store ->
      ignore (Session_store.create store ~id:"ses_gp" ());
      ignore
        (Session_store.create store ~id:"ses_parent" ~parentID:"ses_gp" ());
      (base_agents, "ses_parent", [ "ses_gp"; "ses_parent" ]))
    input_new;
  exec_case "unknown_agent" ~setup:(setup_parent ())
    { input_new with agent = "nope" };
  exec_case "primary_agent" ~setup:(setup_parent ())
    { input_new with agent = "build" };
  exec_case "denied"
    ~script:{ default_script with authorize_ok = false }
    ~setup:(setup_parent ()) input_new;
  exec_case "new_child" ~setup:(setup_parent ()) input_new;
  exec_case "new_child_wait_join" ~wait:true ~join:true
    ~setup:(setup_parent ()) input_new;
  exec_case "new_child_agent_model" ~setup:(setup_parent ())
    { input_new with agent = "coder" };
  exec_case "new_child_inherit"
    ~setup:
      (setup_parent
         ~model:{ providerID = "openai"; id = "gpt"; variant = Some "persistent" }
         ())
    input_new;
  exec_case "new_child_override" ~setup:(setup_parent ())
    { input_new with model = Some "prov/mod#var" };
  exec_case "override_bad_noslash" ~setup:(setup_parent ())
    { input_new with model = Some "noslash" };
  exec_case "override_bad_empty_model" ~setup:(setup_parent ())
    { input_new with model = Some "prov/" };
  exec_case "override_bad_empty_variant" ~setup:(setup_parent ())
    { input_new with model = Some "prov/mod#" };
  exec_case "override_bad_hash" ~setup:(setup_parent ())
    { input_new with model = Some "prov/mod#a#b" };
  exec_case "override_custom_fail"
    ~script:{ default_script with resolve_kind = `Fail "custom resolve fail" }
    ~setup:(setup_parent ())
    { input_new with model = Some "prov/mod" };
  exec_case "session_missing" ~setup:(setup_parent ())
    { input_new with session_id = Some "ses_nope" };
  exec_case "session_not_child"
    ~setup:(fun store ->
      ignore (Session_store.create store ~id:"ses_parent" ());
      ignore (Session_store.create store ~id:"ses_other" ());
      ignore
        (Session_store.create store ~id:"ses_kid" ~parentID:"ses_other" ());
      (base_agents, "ses_parent", [ "ses_parent"; "ses_other"; "ses_kid" ]))
    { input_new with session_id = Some "ses_kid" };
  let setup_child store =
    ignore (Session_store.create store ~id:"ses_parent" ());
    ignore
      (Session_store.create store ~id:"ses_kid" ~parentID:"ses_parent"
         ~agent:"explore" ~title:"kid title" ());
    (base_agents, "ses_parent", [ "ses_parent"; "ses_kid" ])
  in
  exec_case "continue_same" ~setup:setup_child
    { input_new with session_id = Some "ses_kid"; prompt = "more" };
  exec_case "continue_running"
    ~script:{ default_script with running = [ "ses_kid" ] }
    ~setup:setup_child
    { input_new with session_id = Some "ses_kid"; prompt = "more" };
  exec_case "continue_switch_agent" ~setup:setup_child
    { input_new with agent = "coder"; session_id = Some "ses_kid" };
  exec_case "continue_switch_model_only" ~setup:setup_child
    { input_new with session_id = Some "ses_kid"; model = Some "prov/mod" };
  exec_case "continue_switch_both" ~setup:setup_child
    {
      input_new with
      agent = "coder";
      session_id = Some "ses_kid";
      model = Some "prov/mod#v";
    };
  exec_case "continue_switch_custom_ok"
    ~script:{ default_script with switch_kind = `Ok }
    ~setup:setup_child
    { input_new with agent = "coder"; session_id = Some "ses_kid" };
  exec_case "continue_switch_fail"
    ~script:{ default_script with switch_kind = `Fail }
    ~setup:setup_child
    { input_new with agent = "coder"; session_id = Some "ses_kid" };
  exec_case "continue_same_custom_switch_not_called"
    ~script:{ default_script with switch_kind = `Ok }
    ~setup:setup_child
    { input_new with session_id = Some "ses_kid" };
  exec_case "create_folder_fail"
    ~script:{ default_script with create_kind = `Folder "folder gone" }
    ~setup:(setup_parent ()) input_new;
  exec_case "create_other_fail"
    ~script:{ default_script with create_kind = `Other }
    ~setup:(setup_parent ()) input_new;
  exec_case "create_custom_id"
    ~script:{ default_script with create_kind = `Id "ses_custom" }
    ~setup:(fun store ->
      ignore (Session_store.create store ~id:"ses_parent" ());
      (base_agents, "ses_parent", [ "ses_parent"; "ses_custom" ]))
    input_new;
  exec_case "admit_fail"
    ~script:{ default_script with admit_ok = false }
    ~setup:(fun store ->
      ignore (Session_store.create store ~id:"ses_parent" ());
      (base_agents, "ses_parent", [ "ses_parent"; "ses_stub_1" ]))
    input_new;
  scenario "exec_string_error";
  let store = Session_store.create_store () in
  (match
     Tool_task.Subagent.execute ~store ~agents:base_agents
       ~authorize:(fun _ -> true) ~parent_session_id:"ses_ghost" input_new
   with
   | Ok _ -> Printf.printf "ok\n"
   | Error e -> Printf.printf "err %s\n" (dump_str e))

(* ---------- S5: question ---------- *)

let s5 () =
  scenario "question_pure";
  Printf.printf "name=%s id=%s codemode=%s\n" Tool_task.Question.name
    Tool_task.Question.id (dump_bool Tool_task.Question.codemode);
  Printf.printf "desc %s\n" (dump_str Tool_task.Question.description);
  dump_perm_req Tool_task.Question.permission_request;
  Printf.printf "cancelled_msg %s\n"
    (dump_str Tool_task.Question.cancelled_message);
  let q1 : Tool_task.Question.prompt =
    {
      question = "Pick one?";
      header = "Pick";
      options =
        [
          { label = "A"; description = "first" };
          { label = "B"; description = "second" };
        ];
      multiple = None;
    }
  in
  let q2 : Tool_task.Question.prompt =
    {
      question = "Many?";
      header = "Many";
      options = [ { label = "X"; description = "x" } ];
      multiple = Some true;
    }
  in
  let dump_field (f : Tool_task.Question.field) =
    Printf.printf "field key=%s title=%s desc=%s type=%s custom=%s opts=[%s]\n"
      f.key (dump_str f.title) (dump_str f.description) f.type_
      (dump_bool f.custom)
      (String.concat ";"
         (List.map
            (fun (v, l, d) ->
              Printf.sprintf "%s|%s|%s" (dump_str v) (dump_str l)
                (dump_str d))
            f.options))
  in
  dump_field (Tool_task.Question.to_field q1 0);
  dump_field (Tool_task.Question.to_field q2 3);
  dump_field
    (Tool_task.Question.to_field { q1 with multiple = Some false } 1);
  let dump_form label (fr : Tool_task.Question.form_request) =
    Printf.printf "form %s sid=%s title=%s meta=%s\n" label fr.session_id
      (dump_str fr.title) (dump_json fr.metadata);
    List.iter dump_field fr.fields
  in
  dump_form "full"
    (Tool_task.Question.form_request ~session_id:"ses_1"
       ~message_id:"msg_9" ~parent_id:"call_p" ~call_id:"call_1"
       { questions = [ q1; q2 ] });
  dump_form "bare"
    (Tool_task.Question.form_request ~session_id:"ses_1" ~call_id:"call_1"
       { questions = [ q1 ] });
  dump_form "msg_only"
    (Tool_task.Question.form_request ~session_id:"ses_1"
       ~message_id:"msg_9" ~call_id:"call_1" { questions = [] });
  let content label answers =
    Printf.printf "content %s %s\n" label
      (dump_str (Tool_task.Question.to_model_content [ q1; q2 ] answers))
  in
  content "both" [ [ "A" ]; [ "X"; "Y" ] ];
  content "empty_first" [ []; [ "X" ] ];
  content "missing" [ [ "A" ] ];
  content "none" [];
  content "extra" [ [ "A" ]; [ "X" ]; [ "Z" ] ]

let qexec_case label ?(authorize_ok = true) state input =
  scenario ("qexec_" ^ label);
  let authorize req =
    dump_perm_req req;
    authorize_ok
  in
  let ask (fr : Tool_task.Question.form_request) =
    Printf.printf "ask sid=%s meta=%s fields=%d\n" fr.session_id
      (dump_json fr.metadata) (List.length fr.fields);
    state
  in
  match
    (try
       `Done
         (Tool_task.Question.execute ~authorize ~ask ~session_id:"ses_1"
            ~call_id:"call_1" input)
     with Tool_task.Question.Cancelled -> `Raised)
  with
  | `Raised -> Printf.printf "raised cancelled\n"
  | `Done (Error e) -> Printf.printf "err %s\n" (dump_str e)
  | `Done (Ok r) ->
      Printf.printf "ok answers=[%s]\n"
        (String.concat ";"
           (List.map
              (fun vs -> "[" ^ String.concat "," (List.map dump_str vs) ^ "]")
              r.output.answers));
      Printf.printf "content %s\n" (dump_str r.content);
      Printf.printf "metadata %s\n" (dump_json r.metadata)

let s5_exec () =
  let q1 : Tool_task.Question.prompt =
    {
      question = "Pick one?";
      header = "Pick";
      options = [ { label = "A"; description = "first" } ];
      multiple = None;
    }
  in
  let q2 : Tool_task.Question.prompt =
    {
      question = "Many?";
      header = "Many";
      options = [ { label = "X"; description = "x" } ];
      multiple = Some true;
    }
  in
  let input : Tool_task.Question.input = { questions = [ q1; q2 ] } in
  qexec_case "denied" ~authorize_ok:false
    (Tool_task.Question.Answered []) input;
  qexec_case "cancelled_msg"
    (Tool_task.Question.Cancelled (Some "user said no")) input;
  qexec_case "cancelled_bare" (Tool_task.Question.Cancelled None) input;
  qexec_case "answered"
    (Tool_task.Question.Answered
       [ ("q0", Tool_task.Question.Single "A"); ("q1", Tool_task.Question.Multiple [ "X"; "Y" ]) ])
    input;
  qexec_case "answered_partial"
    (Tool_task.Question.Answered [ ("q1", Tool_task.Question.Single "only") ])
    input;
  qexec_case "answered_extra"
    (Tool_task.Question.Answered
       [ ("q9", Tool_task.Question.Single "zzz"); ("q0", Tool_task.Question.Multiple []) ])
    input;
  qexec_case "answered_dup_key"
    (Tool_task.Question.Answered
       [ ("q0", Tool_task.Question.Single "first"); ("q0", Tool_task.Question.Single "second") ])
    input

let qvalidate_case label json =
  scenario ("q_validate_" ^ label);
  match Tool_task.Question.validate (jparse json) with
  | Ok input ->
      Printf.printf "ok n=%d\n" (List.length input.questions);
      List.iteri
        (fun i (q : Tool_task.Question.prompt) ->
          Printf.printf "q%d question=%s header=%s multiple=%s opts=[%s]\n" i
            (dump_str q.question) (dump_str q.header)
            (match q.multiple with None -> "~" | Some b -> dump_bool b)
            (String.concat ";"
               (List.map
                  (fun (o : Tool_task.Question.option_) ->
                    dump_str o.label ^ "|" ^ dump_str o.description)
                  q.options)))
        input.questions
  | Error issues -> Printf.printf "err [%s]\n" (dump_issues issues)

let s5_validate () =
  qvalidate_case "full"
    {|{"questions":[{"question":"Q?","header":"H","options":[{"label":"A","description":"a"}],"multiple":true}]}|};
  qvalidate_case "minimal"
    {|{"questions":[{"question":"Q?","header":"H","options":[]}]}|};
  qvalidate_case "root_arr" {|[]|};
  qvalidate_case "missing" {|{}|};
  qvalidate_case "nonarray" {|{"questions":{}}|};
  qvalidate_case "empty" {|{"questions":[]}|};
  qvalidate_case "prompt_nonobj" {|{"questions":[5]}|};
  qvalidate_case "prompt_missing_fields" {|{"questions":[{}]}|};
  qvalidate_case "prompt_nonstring"
    {|{"questions":[{"question":1,"header":2,"options":"x","multiple":"y"}]}|};
  qvalidate_case "option_nonobj"
    {|{"questions":[{"question":"Q","header":"H","options":[7]}]}|};
  qvalidate_case "option_missing"
    {|{"questions":[{"question":"Q","header":"H","options":[{}]}]}|};
  qvalidate_case "option_nonstring"
    {|{"questions":[{"question":"Q","header":"H","options":[{"label":1,"description":2}]}]}|};
  qvalidate_case "multi_issues"
    {|{"questions":[{"question":"Q","options":[{"label":"A"}]},9]}|};
  scenario "q_input_first";
  (match Tool_task.Question.input_of_json (jparse {|{"questions":[]}|}) with
   | Ok _ -> Printf.printf "ok\n"
   | Error e -> Printf.printf "err %s\n" (dump_str e))

(* ---------- S6: todo ---------- *)

let s6 () =
  scenario "todo_pure";
  Printf.printf "name=%s id=%s codemode=%s\n" Tool_task.Todo.name
    Tool_task.Todo.id (dump_bool Tool_task.Todo.codemode);
  Printf.printf "desc %s\n" (dump_str Tool_task.Todo.description);
  Printf.printf "available t=%s f=%s\n"
    (dump_bool (Tool_task.Todo.available ~enabled:true))
    (dump_bool (Tool_task.Todo.available ~enabled:false));
  dump_perm_req Tool_task.Todo.permission_request;
  List.iter
    (fun s ->
      Printf.printf "status %s -> %s\n" (dump_str s)
        (match Tool_task.Todo.status_of_string s with
         | None -> "~"
         | Some st -> Tool_task.Todo.status_to_string st))
    [ "pending"; "in_progress"; "completed"; "cancelled"; "done"; ""; "Pending" ];
  let todo content status : Tool_task.Todo.info = { content; status } in
  let summ label todos =
    Printf.printf "summarize %s %s\n" label
      (dump_str (Tool_task.Todo.summarize todos))
  in
  summ "empty" [];
  summ "one_pending" [ todo "a" Tool_task.Todo.Pending ];
  summ "all_done"
    [ todo "a" Tool_task.Todo.Completed; todo "b" Tool_task.Todo.Completed ];
  summ "mixed"
    [
      todo "a" Tool_task.Todo.Completed;
      todo "b" Tool_task.Todo.In_progress;
      todo "c" Tool_task.Todo.Pending;
      todo "d" Tool_task.Todo.Cancelled;
      todo "e" Tool_task.Todo.In_progress;
    ];
  summ "active_escape"
    [ todo "say \"hi\"\nbye" Tool_task.Todo.In_progress ];
  summ "only_cancelled" [ todo "x" Tool_task.Todo.Cancelled ];
  Printf.printf "todos_json %s\n"
    (dump_json
       (Tool_task.Todo.todos_to_json
          [ todo "a" Tool_task.Todo.Pending; todo "b" Tool_task.Todo.In_progress ]))

let s6_exec () =
  scenario "todo_exec";
  let todo content status : Tool_task.Todo.info = { content; status } in
  let input1 : Tool_task.Todo.output =
    { todos = [ todo "a" Tool_task.Todo.In_progress; todo "b" Tool_task.Todo.Pending ] }
  in
  let input2 : Tool_task.Todo.output = { todos = [ todo "a" Tool_task.Todo.Completed ] } in
  let show label = function
    | Ok (r : Tool_task.Todo.result) ->
        Printf.printf "%s ok content=%s meta=%s\n" label (dump_str r.content)
          (dump_json r.metadata)
    | Error e -> Printf.printf "%s err %s\n" label (dump_str e)
  in
  show "denied"
    (Tool_task.Todo.execute ~authorize:(fun _ -> false) input1);
  show "no_state" (Tool_task.Todo.execute ~authorize:(fun _ -> true) input1);
  let state = Tool_task.Todo.create_state () in
  show "state1"
    (Tool_task.Todo.execute ~authorize:(fun _ -> true) ~state input1);
  Printf.printf "state_after1 %s\n"
    (dump_json (Tool_task.Todo.todos_to_json state.current));
  show "state2"
    (Tool_task.Todo.execute ~authorize:(fun _ -> true) ~state input2);
  Printf.printf "state_after2 %s\n"
    (dump_json (Tool_task.Todo.todos_to_json state.current));
  show "state_denied_keeps"
    (Tool_task.Todo.execute ~authorize:(fun _ -> false) ~state input1);
  Printf.printf "state_after_denied %s\n"
    (dump_json (Tool_task.Todo.todos_to_json state.current))

let tvalidate_case label json =
  scenario ("t_validate_" ^ label);
  match Tool_task.Todo.validate (jparse json) with
  | Ok input ->
      Printf.printf "ok %s\n"
        (dump_json (Tool_task.Todo.todos_to_json input.todos))
  | Error issues -> Printf.printf "err [%s]\n" (dump_issues issues)

let s6_validate () =
  tvalidate_case "full"
    {|{"todos":[{"content":"a","status":"pending"},{"content":"b","status":"in_progress"},{"content":"c","status":"completed"},{"content":"d","status":"cancelled"}]}|};
  tvalidate_case "empty" {|{"todos":[]}|};
  tvalidate_case "root" {|"x"|};
  tvalidate_case "missing" {|{}|};
  tvalidate_case "nonarray" {|{"todos":{}}|};
  tvalidate_case "item_nonobj" {|{"todos":[3]}|};
  tvalidate_case "item_missing" {|{"todos":[{}]}|};
  tvalidate_case "content_nonstring" {|{"todos":[{"content":1,"status":"pending"}]}|};
  tvalidate_case "status_bad" {|{"todos":[{"content":"a","status":"done"}]}|};
  tvalidate_case "status_nonstring" {|{"todos":[{"content":"a","status":1}]}|};
  tvalidate_case "multi" {|{"todos":[{"status":"x"},5]}|};
  scenario "t_input_first";
  (match Tool_task.Todo.input_of_json (jparse {|{}|}) with
   | Ok _ -> Printf.printf "ok\n"
   | Error e -> Printf.printf "err %s\n" (dump_str e))

let () =
  s0 ();
  s1 ();
  s1_validate ();
  s2 ();
  s3 ();
  s4 ();
  s5 ();
  s5_exec ();
  s5_validate ();
  s6 ();
  s6_exec ();
  s6_validate ();
  Printf.printf "== done\n%!"
