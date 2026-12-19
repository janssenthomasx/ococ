open Ocaml_opencode_lib

let assert_eq name expected actual =
  if expected <> actual then
    failwith
      (Printf.sprintf "assert failed: %s\nexpected: %s\nactual:   %s" name
         expected actual)

let () =
  let tmp =
    Filename.concat (Filename.get_temp_dir_name ())
      ("tui-data-test-" ^ string_of_int (Unix.getpid ()))
  in
  Tui_effects.mkdir_p tmp;
  (* DialogOpen: root sessions only, limit/order from store *)
  let store = Session_store.create_store () in
  let parent =
    match Session_store.create store ~title:"Parent" () with
    | Ok s -> s
    | Error _ -> failwith "create parent"
  in
  let _child =
    match
      Session_store.create store ~parentID:parent.id ~title:"Child" ()
    with
    | Ok s -> s
    | Error _ -> failwith "create child"
  in
  let sessions =
    Tui_data.open_sessions_of_store ~directory:tmp
      ~current_id:parent.id ~tabs:[ parent.id ] store
  in
  assert_eq "open root only" "1" (string_of_int (List.length sessions));
  assert_eq "open title" "Parent" (List.hd sessions).title;
  assert ((List.hd sessions).in_tab && (List.hd sessions).running);
  let projects = Tui_data.open_projects_of ~directory:tmp sessions in
  assert_eq "open projects dedupe" "2" (string_of_int (List.length projects));
  assert_eq "matched id"
    (Option.value (Tui_data.open_matched_id_of_filter store parent.id)
       ~default:"none")
    parent.id;
  assert (Tui_data.open_matched_id_of_filter store "hello" = None);
  (* DialogPair: real pair_issue through server handler state *)
  (match
     Tui_data.pair_load_of ~urls:[ "http://127.0.0.1:49374" ] ()
   with
   | Tui_screens.Pair_loaded info ->
       assert_eq "pair minutes" "5" (string_of_int info.minutes);
       assert info.loopback;
       assert (
         match info.links with
         | [ link ] ->
             String.length link > 30
             && String.sub link 0 36 = "http://127.0.0.1:49374/auth/connect/"
         | _ -> false)
   | _ -> failwith "pair loaded");
  (* DialogUpdate: injected fetcher *)
  let check body =
    Tui_data.update_state_of_check
      {
        fetch = (fun _ -> body);
        current = "2.5.1";
        channel = "latest";
      }
  in
  assert (check (Ok {|{"version":"2.6.0"}|}) = Tui_screens.Update_available_version "2.6.0");
  assert (check (Ok {|{"version":"2.5.1"}|}) = Tui_screens.Update_current);
  (match check (Error "offline") with
   | Tui_screens.Update_check_failed "offline" -> ()
   | _ -> failwith "update check failed");
  (* Experiments: config + env lock + persistence *)
  let config_path = Filename.concat tmp "tui.json" in
  let config =
    Tui_data.save_experiment ~path:config_path (Json.Object [])
      "session-find" true
  in
  assert_eq "experiment saved" "true"
    (match List.assoc_opt "session-find"
             (Tui_data.experiments_config_of config)
     with
     | Some true -> "true"
     | _ -> "false");
  let reloaded = Tui_effects.load_config config_path in
  assert (
    List.assoc_opt "session-find" (Tui_data.experiments_config_of reloaded)
    = Some true);
  assert (
    Tui_data.flag_source_env
      ~getenv:(fun _ -> Some "all,-rich_media") "rich_media");
  assert (
    not
      (Tui_data.flag_enabled_of
         ~getenv:(fun _ -> Some "all,-rich_media")
         ~config ~channel:"latest" "rich_media"));
  assert (
    Tui_data.flag_enabled_of ~getenv:(fun _ -> None) ~config
      ~channel:"dev" "rich_media");
  (* Stash: JSONL round trip, cap, remove re-reads file *)
  let stash = Filename.concat tmp "prompt-stash.jsonl" in
  ignore (Tui_data.stash_push ~path:stash ~now_ms:1000. "first");
  let entries = Tui_data.stash_push ~path:stash ~now_ms:2000. "second\nline" in
  assert_eq "stash count" "2" (string_of_int (List.length entries));
  let loaded = Tui_data.load_stash ~path:stash in
  assert_eq "stash reload" "second\nline" (List.nth loaded 1).text;
  let kept =
    Tui_data.stash_remove ~path:stash (List.hd loaded).stash_id
  in
  assert_eq "stash remove" "1" (string_of_int (List.length kept));
  let many =
    List.init 55 (fun i ->
        {
          Tui_screens.stash_id = "s" ^ string_of_int i;
          text = "t" ^ string_of_int i;
          timestamp_ms = float_of_int i;
        })
  in
  assert_eq "stash cap" "50"
    (string_of_int (List.length (Tui_data.write_stash ~path:stash many)));
  assert_eq "stash parse invalid" "1"
    (string_of_int
       (List.length
          (Tui_data.parse_stash
             "not json\n{\"prompt\":{\"text\":\"ok\"},\"timestamp\":5}\n")));
  (* Shell polling: seek to tail page, append, cap, errors *)
  let poll, more =
    Tui_data.shell_poll_step Tui_data.shell_poll_init
      ~head_size:(Tui_data.shell_page_bytes + 10)
      {
        page_output = "hello";
        page_cursor = Tui_data.shell_page_bytes + 10;
        page_size = Tui_data.shell_page_bytes + 10;
      }
  in
  assert (poll.omitted && not more);
  assert_eq "shell output" "hello" poll.output;
  let poll = Tui_data.shell_poll_error poll ~not_found:true in
  assert (poll.missing && poll.error = Some "Shell output is no longer available.");
  (* Usage: signed out / limits / session fallback *)
  assert_eq "usage signed out" Tui_effects.usage_signed_out_line
    (List.hd
       (Tui_data.usage_lines_of ~signed_in:false
          ~fetch_limits:(fun () -> None) ~tokens:None ~cost:0.
          ~model_name:None));
  let limits =
    Json.parse
      {|{"workspace":{"name":"Acme"},"go":{"weekly":{"percent":42.4,"resetsAt":123}},"limits":[{"name":"Model B","left":1.5},{"name":"Model A"}]}|}
    |> Result.get_ok
  in
  let lines =
    Tui_data.usage_lines_of ~signed_in:true
      ~fetch_limits:(fun () -> Some limits) ~tokens:None ~cost:0.
      ~model_name:None
  in
  assert_eq "usage workspace" "Workspace: Acme" (List.hd lines);
  assert (List.mem "Weekly limit  resets 123  42% used" lines);
  assert (List.mem "Model B  $1.50 left" lines);
  (* Assembled env snapshot + hooks persistence *)
  let paths : Global_paths.t =
    {
      home = tmp;
      data = tmp;
      cache = tmp;
      config = tmp;
      state = tmp;
      tmp;
      bin = tmp;
      log = tmp;
      repos = tmp;
      db = Filename.concat tmp "opencode.db";
    }
  in
  let env : Tui_data.env =
    {
      paths;
      directory = tmp;
      version = "2.5.1";
      channel = "latest";
      store;
      deep = None;
      current_session_id = Some parent.id;
      server_urls = [ "http://127.0.0.1:49374" ];
      signed_in = false;
      fetch_limits = (fun () -> None);
      project_info = None;
      fetch_update = (fun _ -> Ok {|{"version":"2.5.1"}|});
      model_name = None;
      tokens = Some 10;
      cost = 0.5;
    }
  in
  let screens = Tui_data.screens_of_env env in
  assert_eq "screens sessions" "1"
    (string_of_int (List.length screens.open_sessions));
  assert (screens.update_state = Tui_screens.Update_current);
  let hooks = Tui_wiring.hooks_of_env env in
  hooks.on_experiment_changed "client-mcp" true;
  let config = Tui_effects.load_config (Tui_data.tui_config_path paths) in
  assert (
    List.assoc_opt "client-mcp" (Tui_data.experiments_config_of config)
    = Some true);
  (match hooks.on_rename_submit parent.id "Renamed" with
   | Ok () -> assert_eq "rename" "Renamed" (Option.get parent.title)
   | Error message -> failwith message);
  print_endline "test_tui_data ok"
