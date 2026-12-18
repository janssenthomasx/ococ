open Ocaml_opencode_lib
open Agent

let home = "/home/tester"
let agents = builtins ~home ()
let registry = registry_of agents
let find id = Option.get (get registry id)
let last_rule agent = List.nth agent.permissions (List.length agent.permissions - 1)

let () =
  (* built-in ids, names, modes, hidden *)
  assert (
    List.map (fun (a : info) -> a.id) agents
    = [ "build"; "general"; "explore"; "compaction"; "title"; "summary"; "plan" ]);
  let build = find "build" in
  assert (build.name = "Build" && build.mode = Primary && not build.hidden);
  assert (
    build.description
    = Some "The default agent. Executes tools based on configured permissions.");
  (* browser deny is appended by apply_config, after config *)
  let configured =
    apply_config ~home registry Config.empty
  in
  assert (
    last_rule (Option.get (get configured "build"))
    = rule "skill" "browser" Permission.Deny);
  let general = find "general" in
  assert (general.mode = Subagent);
  assert (
    last_rule (Option.get (get configured "general"))
    = rule "skill" "browser" Permission.Deny);
  let explore = find "explore" in
  assert (explore.mode = Subagent && explore.system = Some prompt_explore);
  assert (
    Permission.evaluate_all
      (Permission.from_rules [ explore.permissions ])
      "edit" [ "src/main.ml" ]
    = Permission.Deny);
  assert (
    Permission.evaluate_all
      (Permission.from_rules [ explore.permissions ])
      "read" [ ".env" ]
    = Permission.Ask);
  assert (
    Permission.evaluate_all
      (Permission.from_rules [ explore.permissions ])
      "read" [ ".env.example" ]
    = Permission.Allow);
  (* full codemode adds execute allow to explore only *)
  let codemode = builtins ~home ~full_codemode:true () in
  let explore_cm = List.find (fun (a : info) -> a.id = "explore") codemode in
  assert (last_rule explore_cm = rule "execute" "*" Permission.Allow);
  (* hidden primaries; title/summary deny everything after defaults *)
  List.iter
    (fun id ->
      let agent = find id in
      assert (agent.mode = Primary && agent.hidden))
    [ "compaction"; "title"; "summary" ];
  assert ((find "title").system = Some prompt_title);
  assert ((find "summary").system = Some prompt_summary);
  assert (
    Permission.evaluate_all
      (Permission.from_rules [ (find "title").permissions ])
      "read" [ "x" ]
    = Permission.Deny);
  (* plan: question allow, edit deny except plan directory *)
  let plan = find "plan" in
  assert (plan.mode = Primary && not plan.hidden);
  let plan_policy = Permission.from_rules [ plan.permissions ] in
  assert (
    Permission.evaluate_all plan_policy "edit" [ "/home/tester/project/a.ml" ]
    = Permission.Deny);
  assert (
    Permission.evaluate_all plan_policy "edit"
      [ "/home/tester/.opencode/plan/notes.md" ]
    = Permission.Allow);
  (match plan.instructions with
   | Some (Selected_unselected { selected; unselected }) ->
       assert (selected = plan_selected ~home);
       assert (unselected = plan_unselected)
   | _ -> assert false);
  (* Info.default for a fresh agent *)
  let fresh = default_info "custom" in
  assert (fresh.name = "custom" && fresh.mode = Primary && not fresh.hidden);
  assert (fresh.permissions = default_permissions);
  assert (fresh.model = None && fresh.steps = None && fresh.color = None);
  (* selection: default build, list puts selected first *)
  assert ((Option.get (selected_default registry)).id = "build");
  assert ((List.hd (list registry)).id = "build");
  assert ((select registry None).id = "build");
  assert ((select registry (Some "explore")).id = "explore");
  assert (resolve registry (Some "missing") = None);
  (* configured default must be selectable; subagent/hidden fall back *)
  let reg = set_default registry (Some "plan") in
  assert ((Option.get (selected_default reg)).id = "plan");
  assert ((List.hd (list reg)).id = "plan");
  let reg = set_default registry (Some "general") in
  assert ((Option.get (selected_default reg)).id = "build");
  let reg = set_default registry (Some "title") in
  assert ((Option.get (selected_default reg)).id = "build");
  (* build removed: first selectable wins; none selectable: default id *)
  let reg = remove registry "build" in
  assert ((Option.get (selected_default reg)).id = "plan");
  let reg = remove reg "plan" in
  assert (selected_default reg = None);
  assert ((select reg None).id = "build");
  assert ((select reg None).info = None);
  (* editor update creates from default and forces id *)
  let reg =
    update registry "reviewer" (fun agent ->
        { agent with id = "other"; description = Some "Reviews" })
  in
  let reviewer = Option.get (get reg "reviewer") in
  assert (reviewer.id = "reviewer" && reviewer.name = "reviewer");
  assert (reviewer.permissions = default_permissions);
  (* config overlay *)
  let config =
    match
      Config.parse_text
        {|{
          "default_agent": "plan",
          "permissions": [{"action": "read", "resource": "~/private/**", "effect": "deny"}],
          "agents": {
            "build": {
              "model": "anthropic/claude-sonnet-4#high",
              "steps": 40,
              "color": "#ff8800",
              "request": {
                "headers": {"x-test": "1"},
                "body": {"temperature": 0.2},
                "settings": {"temperature": 0.9}
              },
              "permissions": [{"action": "shell", "resource": "git *", "effect": "allow"}]
            },
            "reviewer": {"mode": "subagent", "description": "Reviews code"},
            "general": {"disabled": true}
          }
        }|}
    with
    | Ok (config, _) -> config
    | Error error -> failwith (Json.error_to_string error)
  in
  let reg = apply_config ~home registry config in
  assert ((Option.get (selected_default reg)).id = "plan");
  assert (get reg "general" = None);
  let build = Option.get (get reg "build") in
  assert (
    Option.map Model_ref.to_string build.model
    = Some "anthropic/claude-sonnet-4#high");
  assert (build.steps = Some 40 && build.color = Some "#ff8800");
  assert (build.request.headers = [ ("x-test", "1") ]);
  assert (temperature build = Some 0.2);
  (* global permission appended (home expanded) before agent rules *)
  let build_policy = Permission.from_rules [ build.permissions ] in
  assert (
    Permission.evaluate_all build_policy "read"
      [ "/home/tester/private/key.pem" ]
    = Permission.Deny);
  assert (
    Permission.evaluate_all build_policy "shell" [ "git status" ]
    = Permission.Allow);
  (* config-created agent starts from default plus global permissions *)
  let reviewer = Option.get (get reg "reviewer") in
  assert (reviewer.mode = Subagent);
  assert (reviewer.description = Some "Reviews code");
  assert (
    Permission.evaluate_all
      (Permission.from_rules [ reviewer.permissions ])
      "read" [ "/home/tester/private/key.pem" ]
    = Permission.Deny);
  (* system parts: agent.system replaces default; instructions second *)
  assert (
    system_parts ~default_prompt:"DEFAULT" build
      ~initial_instructions:[ "date"; "env" ]
    = [ "DEFAULT"; "date\n\nenv" ]);
  assert (
    system_parts ~default_prompt:"DEFAULT" explore ~initial_instructions:[]
    = [ prompt_explore ]);
  assert (List.nth instruction_section_order 11 = "agent");
  (* instruction texts: plain text introduced under agent name *)
  let custom =
    { (default_info "custom") with
      name = "Custom";
      instructions = Some (Text "Be terse.")
    }
  in
  let texts = Option.get (instruction_texts custom) in
  assert (
    texts.active
    = "You are the Custom agent. Follow these instructions while you are \
       the Custom agent:\n\nBe terse.");
  assert (
    render_instruction_change ~previous:None ~current:(Some texts)
    = Some texts.active);
  assert (
    render_instruction_change ~previous:(Some texts) ~current:(Some texts)
    = None);
  let plan_texts = Option.get (instruction_texts plan) in
  assert (
    render_instruction_change ~previous:(Some plan_texts)
      ~current:(Some texts)
    = Some (plan_unselected ^ "\n\n" ^ texts.active));
  assert (render_instruction_removed ~selected_id:"plan" plan_texts = None);
  assert (
    render_instruction_removed ~selected_id:"build" plan_texts
    = Some plan_unselected);
  print_endline "test_agent ok"
