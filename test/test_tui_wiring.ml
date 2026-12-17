open Ocaml_opencode_lib

let model_info ~id ~cost ~enabled ~type_ : Models_catalog.model_info =
  {
    id = "opencode/" ^ id;
    model_id = id;
    provider_id = "opencode";
    canonical = None;
    type_;
    family = None;
    name = id;
    package = None;
    settings = None;
    headers = None;
    body = None;
    capabilities =
      { tools = true; input = [ "text" ]; output = [ "text" ]; temperature = None; reasoning_updates = None; tools_async = None; reasoning_block_binding = None; tools_freeform = None };
    variants = [];
    released = 0.;
    cost;
    status = "active";
    enabled;
    limit_context = 200000;
    limit_input = None;
    speed = None;
    promotion = None;
    limit_output = 32000;
  }

let free_cost : Models_catalog.cost =
  { tier_size = None; input = 0.; output = 0.; cache_read = 0.; cache_write = 0. }

let paid_cost = { free_cost with input = 1. }

let catalog : Models_catalog.catalog =
  [
    {
      provider =
        {
          id = "opencode";
          canonical = None;
          integration_id = None;
          name = "OpenCode";
          activation = Enabled;
          package = "@ai-sdk/openai-compatible";
          settings = None;
          headers = None;
          body = None;
          identity = None;
        };
      models =
        [
          model_info ~id:"muse-ember-1.1-free" ~cost:[ free_cost ]
            ~enabled:true ~type_:"chat";
          model_info ~id:"paid" ~cost:[ paid_cost ] ~enabled:true
            ~type_:"chat";
          model_info ~id:"disabled" ~cost:[ free_cost ] ~enabled:false
            ~type_:"chat";
          model_info ~id:"image" ~cost:[ free_cost ] ~enabled:true
            ~type_:"image";
        ];
      environment = [ "OPENCODE_API_KEY" ];
    };
  ]

let () =
  (* models snapshot: enabled chat only, free flagged *)
  let models = Tui_wiring.models_of_catalog catalog in
  assert (List.length models = 2);
  let free = List.hd models in
  assert (free.model_id = "muse-ember-1.1-free" && free.free);
  assert (free.provider_name = "OpenCode");
  assert (not (List.nth models 1).free);
  (* agents snapshot: selectable only, default first *)
  let registry =
    Agent.registry_of (Agent.builtins ~home:"/tmp" ())
  in
  let agents = Tui_wiring.agents_of_registry registry in
  assert (List.mem_assoc "build" agents);
  assert (not (List.mem_assoc "compaction" agents));
  (* sessions snapshot with categories *)
  let store = Session_store.create_store () in
  let session = Session.create_new ~title:"Hello" () in
  ignore (Session_store.put store session);
  let sessions = Tui_wiring.sessions_of_store store in
  assert (List.length sessions = 1);
  assert ((List.hd sessions).title = "Hello");
  assert ((List.hd sessions).category = "Today");
  (* file candidates skip VCS trees *)
  let dir = Filename.temp_file "tui-wiring" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let write path =
    let oc = open_out (Filename.concat dir path) in
    output_string oc "x";
    close_out oc
  in
  Unix.mkdir (Filename.concat dir ".git") 0o755;
  write "a.ml";
  write ".git/config";
  let files = Tui_wiring.file_candidates dir in
  assert (List.map (fun (f : Tui_input.completion_option) -> f.value) files
          = [ "a.ml" ]);
  (* data + state construction feeds Tui_app *)
  let data =
    Tui_wiring.data_of ~directory:dir ~catalog ~agents:registry ~store ()
  in
  assert (List.length data.models = 2);
  assert (data.candidates.files <> []);
  assert (data.candidates.agents <> []);
  assert (data.candidates.commands <> []);
  let state =
    Tui_wiring.create_state ~width:120 ~height:30
      ~model:"muse-ember-1.1-free" ~provider:"opencode" ~directory:dir
      ~data session
  in
  assert (state.models = data.models);
  assert (state.sessions = data.sessions);
  assert (state.sidebar.title = "Hello");
  let lines = Tui_app.render_lines ~width:120 ~height:30 state in
  assert (List.length lines = 30);
  (* ctrl+p opens palette through the wiring state *)
  let state, action =
    Tui_app.step_term_event state (`Key (`ASCII 'p', [ `Ctrl ]))
  in
  assert (action = Tui_app.Continue);
  assert (Tui_app.dialog_open state);
  (* refresh keeps dialog, swaps snapshots *)
  let state = Tui_wiring.refresh_data state Tui_wiring.empty_data in
  assert (state.models = []);
  assert (Tui_app.dialog_open state);
  (* usage from history *)
  ignore
    (Session.add_message session
       (Message.assistant_text ~agent:"build"
          ~model:{ id = "m"; providerID = "opencode"; variant = None }
          ~cost:0.5
          ~tokens:
            {
              Message.input = 100.;
              output = 50.;
              reasoning = 0.;
              cache_read = 0.;
              cache_write = 0.;
            }
          "hi"));
  let tokens, cost = Tui_wiring.usage_of_session session in
  assert (tokens = Some 150);
  assert (cost = 0.5);
  print_endline "test_tui_wiring ok"
