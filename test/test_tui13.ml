(* Batch20 tui13: full-screen 1:1 elements — sidebar column
   alignment, home tab strip + draft tab + tabs.json persistence,
   assistant footer duration/tok-s, session prompt has no
   placeholder, home centering, legacy config variants. *)

open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let index_of haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then -1
    else if String.sub haystack i n = needle then i
    else go (i + 1)
  in
  go 0

let model : Message.model_ref =
  { providerID = "mock"; id = "mock-1"; variant = None }

let tokens : Message.tokens =
  {
    input = 220300.;
    output = 10.;
    reasoning = 0.;
    cache_read = 0.;
    cache_write = 0.;
  }

let () =
  (* --- session screen: sidebar aligned, footer metrics --- *)
  let session = Session.create_new ~title:"Hello from mock." () in
  let user =
    Message.User
      {
        base =
          { id = "msg_user"; metadata = None; time_created = 1_000L };
        text = "hi";
        files = None;
        agents = None;
        skills = None;
      }
  in
  ignore (Session.add_message session user);
  let assistant =
    Message.assistant ~agent:"build" ~model ~tokens
      ~time_created:1_100L ~time_first_token:1_200L
      ~time_streamed:1_300L ~time_completed:1_429L
      [ Message.Text { text = "Hello from mock."; native = None } ]
  in
  ignore (Session.add_message session assistant);
  (* SessionTurn duration: prompt -> completed; tps over decode *)
  assert (Tui_message.turn_duration (Session.history session) assistant = Some 429);
  (match
     Tui_message.turn_tokens_per_second (Session.history session) assistant
   with
   | Some value -> assert (abs_float (value -. 100.) < 0.01)
   | None -> assert false);
  let tui =
    Tui.create ~model:"mock-1" ~provider:"mock"
      ~model_label:"Mock One" ~provider_label:"MockProv" ~auto:true
      ~directory:"/tmp/proj" ~color_enabled:false
      ~context_limit:1000000 session
  in
  let sidebar =
    Tui_sidebar.create_sidebar ~title:"Hello from mock."
      ~tokens:220310 ~percent:22
      ~mcp:
        [
          {
            Tui_sidebar.name = "echo";
            status = Tui_sidebar.Connected;
          };
        ]
      ~directory:"~/proj:master" ~color_enabled:false ()
  in
  let state =
    Tui_app.create ~width:160 ~height:40 ~sidebar tui
  in
  let lines =
    Tui_app.render_lines ~color:false ~width:160 ~height:40 state
  in
  let screen = String.concat "\n" lines in
  (* tab strip, sidebar title/context/mcp, footer usage *)
  assert (contains screen "Hello from mock.");
  assert (contains screen "Context");
  assert (contains screen "220,310 tokens");
  assert (contains screen "22% used");
  assert (contains screen "MCP");
  assert (contains screen "Connected");
  assert (contains screen "220.3K (22%)  ctrl+p commands");
  assert (contains screen "Build auto");
  assert (contains screen "Mock One MockProv");
  (* assistant footer: blank row, then duration + tok/s *)
  assert (contains screen "Build · Mock One · 429ms · 100.0 tok/s");
  (* sidebar column starts at 118; tokens line is not pulled left *)
  let tokens_line =
    List.find (fun line -> contains line "220,310 tokens") lines
  in
  assert (index_of tokens_line "220,310" = 120);
  let mcp_line =
    List.find (fun line -> contains line "Connected") lines
  in
  (* right padding 2 inside the 42-wide sidebar *)
  assert
    (Tui.text_width
       (String.sub mcp_line 0
          (index_of mcp_line "Connected" + String.length "Connected"))
     = 158);
  (* session prompt has no placeholder (home only) *)
  assert (not (contains screen "Ask anything"));
  (* --- home: draft tab + stored tabs strip, placeholder --- *)
  let home_session = Session.create_new () in
  let home_tui =
    Tui.create ~model:"mock-1" ~provider:"mock"
      ~model_label:"Mock One" ~provider_label:"MockProv" ~auto:true
      ~directory:"/tmp/proj" ~color_enabled:false home_session
  in
  let tabs =
    Tui_sidebar.create_tabs ~color_enabled:false
      [
        Tui_sidebar.make_tab ~title:"Hello from mock." "ses_stored";
        Tui_sidebar.make_tab ~title:Tui_sidebar.new_session_tab_title
          ~draft:true (Session.id home_session);
      ]
      (Session.id home_session)
  in
  let home_state =
    Tui_app.create ~width:160 ~height:40 ~tabs home_tui
  in
  let home_lines =
    Tui_app.render_lines ~color:false ~width:160 ~height:40 home_state
  in
  let home_screen = String.concat "\n" home_lines in
  assert (contains (List.hd home_lines) "+ New session");
  assert (contains home_screen "Ask anything");
  (* prompt centered with the odd remainder on the left *)
  let prompt_line =
    List.find (fun line -> contains line "Ask anything") home_lines
  in
  assert (index_of prompt_line "┃" > 40);
  (* --- tabs.json round trip, draft excluded --- *)
  let path = Filename.temp_file "tabs" ".json" in
  Tui_sidebar.save_stored_tabs ~path ~directory:"/tmp/proj"
    [
      Tui_sidebar.make_tab ~title:"Hello from mock." "ses_stored";
      Tui_sidebar.make_tab ~title:"New session" ~draft:true "ses_draft";
    ];
  let loaded = Tui_sidebar.load_stored_tabs ~path ~directory:"/tmp/proj" () in
  assert (List.length loaded = 1);
  assert ((List.hd loaded).Tui_sidebar.session_id = "ses_stored");
  assert ((List.hd loaded).Tui_sidebar.title = Some "Hello from mock.");
  Sys.remove path;
  (* --- legacy config variants object -> catalog variants --- *)
  let config =
    match
      (match
         Json.parse
           {|{"model":"mock/mock-1","provider":{"mock":{"npm":"@ai-sdk/openai-compatible","name":"MockProv","options":{"baseURL":"http://127.0.0.1:1/v1"},"models":{"mock-1":{"name":"Mock One","variants":{"high":{"reasoningEffort":"high"},"low":{"reasoningEffort":"low"}}}}}}}|}
       with
       | Ok json ->
           let normalized, _ = Config_load.normalize_legacy json in
           Config.decode normalized
       | Error _ -> assert false)
    with
    | Ok (config, _) -> config
    | Error _ -> assert false
  in
  let catalog, _ = Models_catalog.apply_config [] config in
  (match Models_catalog.find_model catalog "mock" "mock-1" with
   | Some info ->
       let ids =
         List.map (fun (v : Models_catalog.variant) -> v.id) info.variants
       in
       assert (ids = [ "high"; "low" ])
   | None -> assert false);
  print_endline "test_tui13 ok"
