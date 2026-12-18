(* TUI residual: plugins server inventory feeding + toggle effect,
   diff branch/committed/turn sources + split alignment, terminal
   SGR/resize/title, thinking click expand + global grouping. *)

open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let join lines = String.concat "\n" lines

let make_state ?(width = 120) ?(height = 40) ?screens session =
  let tui =
    Tui.create ~agent:"build" ~model:"big-pickle" ~provider:"opencode"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  let state = Tui_app.create ~width ~height tui in
  match screens with
  | Some screens -> Tui_app.set_screens state screens
  | None -> state

let lines_text state =
  Tui_app.render_lines ~color:false ~width:(Tui_app.width state)
    ~height:(Tui_app.height state) state
  |> join

let reasoning text created completed =
  Message.Reasoning
    {
      text;
      native = None;
      time_created = Some created;
      time_completed = completed;
    }

let assistant content =
  Message.assistant ~agent:"build"
    ~model:{ Message.id = "m1"; providerID = "p1"; variant = None }
    content

let () =
  (* --- plugins: server+tui rows from inventory, toggle gates --- *)
  let infos =
    [
      {
        Plugin.id = Some "acme";
        source =
          Plugin.Package
            {
              target = "acme-plugin";
              version = Some "1.2.3";
              outdated = true;
              updating = false;
            };
        features =
          { Plugin.no_features with server = true; tui = true };
        state = Plugin.Active;
      };
      {
        Plugin.id = Some "srv-only";
        source = Plugin.Local "/tmp/srv";
        features = { Plugin.no_features with server = true };
        state = Plugin.Active;
      };
      {
        Plugin.id = Some "tui-only";
        source = Plugin.Local "/tmp/tui";
        features = { Plugin.no_features with tui = true };
        state = Plugin.Active;
      };
    ]
  in
  let entries = Tui_feature.plugin_entries_of_infos infos in
  assert (
    List.exists
      (fun (e : Tui_feature.plugin_entry) ->
        e.key = "server:acme" && e.runtime = `Server)
      entries);
  assert (
    List.exists
      (fun (e : Tui_feature.plugin_entry) ->
        e.key = "tui:acme" && e.runtime = `Tui)
      entries);
  assert (
    not
      (List.exists
         (fun (e : Tui_feature.plugin_entry) -> e.key = "tui:srv-only")
         entries));
  assert (
    not
      (List.exists
         (fun (e : Tui_feature.plugin_entry) -> e.key = "server:tui-only")
         entries));
  (* features from entrypoints *)
  let features =
    Plugin.features_of_entrypoints
      {
        Plugin.no_entrypoints with
        server = Some "server.js";
        tui = Some "tui.js";
      }
  in
  assert (features.server && features.tui && not features.rpc);
  (* toggle effect: disabled diff/stats commands do not open *)
  let session = Session.create_new ~title:"t" () in
  let state = make_state session in
  let state =
    { state with plugin_disabled = [ "opencode.diff"; "opencode.stats" ] }
  in
  let state, _ = Tui_app.dispatch_command state "diff.open" in
  assert (state.Tui_app.panel = None);
  let state, _ = Tui_app.dispatch_command state "stats.open" in
  assert (state.Tui_app.panel = None);
  let state = Tui_app.plugin_toggle_revert state "opencode.diff" in
  assert (not (List.mem "opencode.diff" state.plugin_disabled));
  let state, _ = Tui_app.dispatch_command state "diff.open" in
  assert (Option.map fst state.Tui_app.panel = Some Tui_app.Diff);

  (* --- diff split alignment --- *)
  let split =
    Tui_feature.split_diff_lines ~width:43
      [
        "diff --git a/f b/f";
        "@@ -1,4 +1,4 @@";
        " context";
        "-old one";
        "-old two";
        "+new one";
        " tail";
      ]
  in
  let text = join split in
  assert (contains text "context");
  (* context in both columns *)
  assert (contains text "context              │ context");
  (* deletion/addition paired, shorter side blank *)
  assert (contains text "-old one");
  assert (contains text "+new one");
  assert (contains text "-old two");
  let paired =
    List.find (fun l -> contains l "-old one") split
  in
  assert (contains paired "+new one");
  let unpaired =
    List.find (fun l -> contains l "-old two") split
  in
  assert (not (contains unpaired "+"));

  (* --- diff sources on a real repo --- *)
  let dir = Filename.temp_file "tui8" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let sh cmd =
    ignore (Sys.command (Printf.sprintf "cd %s && %s" (Filename.quote dir) cmd))
  in
  sh "git init -q -b main && git config user.email t@t && git config user.name t";
  let write name body =
    let oc = open_out (Filename.concat dir name) in
    output_string oc body;
    close_out oc
  in
  write "a.txt" "one\n";
  sh "git add . && git commit -qm base && git checkout -qb feature";
  write "a.txt" "two\n";
  sh "git commit -qam change";
  write "a.txt" "three\n";
  write "new.txt" "fresh\n";
  let branch_files, branch_detail =
    Tui_data.diff_files_of_source ~directory:dir ~mode:"branch" ()
  in
  assert (branch_detail = Some "vs main");
  assert (
    List.exists
      (fun (f : Tui_feature.diff_file) ->
        f.file = "a.txt" && contains f.patch "+three")
      branch_files);
  assert (
    List.exists
      (fun (f : Tui_feature.diff_file) ->
        f.file = "new.txt" && f.status = "added")
      branch_files);
  let committed_files, committed_detail =
    Tui_data.diff_files_of_source ~directory:dir ~mode:"committed" ()
  in
  assert (committed_detail = Some "vs main");
  assert (
    List.exists
      (fun (f : Tui_feature.diff_file) ->
        f.file = "a.txt" && contains f.patch "+two"
        && not (contains f.patch "+three"))
      committed_files);
  assert (
    not
      (List.exists
         (fun (f : Tui_feature.diff_file) -> f.file = "new.txt")
         committed_files));
  let working_files, working_detail =
    Tui_data.diff_files_of_source ~directory:dir ~mode:"working" ()
  in
  assert (working_detail = Some "vs HEAD");
  assert (
    List.exists
      (fun (f : Tui_feature.diff_file) -> contains f.patch "+three")
      working_files);
  (* turn: only files the latest turn touched *)
  let turn_messages =
    [
      Message.user "edit it";
      assistant
        [
          Message.Tool
            {
              id = "call1";
              name = "edit";
              state =
                Message.Completed
                  {
                    input =
                      [
                        ( "filePath",
                          Message.String (Filename.concat dir "a.txt") );
                      ];
                    content = [];
                    metadata = None;
                  };
              executed = None;
              native = None;
              time_created = 0L;
              time_ran = None;
              time_completed = Some 1L;
            };
          Message.Text { text = "done"; native = None };
        ];
    ]
  in
  let turn_files =
    Tui_data.turn_files_of_messages ~directory:dir turn_messages
  in
  assert (turn_files = [ "a.txt" ]);
  let turn_diff, turn_detail =
    Tui_data.diff_files_of_source ~directory:dir ~mode:"turn"
      ~turn_files ()
  in
  assert (turn_detail = None);
  assert (List.length turn_diff = 1);
  sh ("cd / && rm -rf " ^ Filename.quote dir);

  (* --- terminal SGR / title / resize --- *)
  let vt = Tui_feature.vt_create ~cols:20 ~rows:4 in
  Tui_feature.vt_feed vt "\027[31mred\027[0m plain\r\n";
  Tui_feature.vt_feed vt "\027]2;my title\007hello";
  assert (Tui_feature.vt_title vt = Some "my title");
  let plain = join (Tui_feature.vt_lines vt) in
  assert (contains plain "red plain");
  assert (contains plain "hello");
  let styled = join (Tui_feature.vt_styled_lines vt) in
  assert (contains styled "\027[0;31mred");
  assert (contains styled "\027[0m");
  Tui_feature.vt_resize vt ~cols:10 ~rows:2;
  assert (List.length (Tui_feature.vt_lines vt) = 2);
  (* app: feed updates pane title, resize keeps screen *)
  let session = Session.create_new ~title:"t" () in
  let state = make_state session in
  let state =
    Tui_app.open_terminal_pane state ~title:"Terminal" ~cols:80 ~rows:20
  in
  let state = Tui_app.feed_terminal state "\027]0;vim\007" in
  assert (state.Tui_app.terminal_title = "vim");
  let state, _ =
    Tui_app.step_term_event state (`Resize (100, 30))
  in
  assert (state.Tui_app.terminal_active);
  assert (contains (lines_text state) "vim");

  (* --- thinking global grouping across messages --- *)
  let messages =
    [
      assistant [ reasoning "**First**\n\nbody one" 1000L (Some 2000L) ];
      assistant
        [
          reasoning "**Second**\n\nbody two" 2000L (Some 3500L);
          Message.Text { text = "done"; native = None };
        ];
    ]
  in
  let text =
    join
      (Tui_message.render_messages ~color:false ~width:80
         ~verbosity:Tui_message.Medium messages)
  in
  assert (contains text "+ Thought: Second · 2 steps · 2.5s");
  assert (not (contains text "body one"));
  let keys = Tui_message.reasoning_group_keys messages in
  assert (List.length keys = 1);
  (* expanded group shows bodies with - Thought header *)
  let text =
    join
      (Tui_message.render_messages ~color:false ~width:80
         ~verbosity:Tui_message.Medium ~expanded_groups:keys messages)
  in
  assert (contains text "body one");
  assert (contains text "body two");
  (* click the Thought row toggles expansion in the app *)
  let session = Session.create_new ~title:"t" () in
  Session.add_user session "hi";
  List.iter (fun m -> ignore (Session.add_message session m)) messages;
  let state =
    make_state ~width:80 ~height:24
      ~screens:
        {
          Tui_screens.default_data with
          session_verbosity = "medium";
        }
      session
  in
  let lines =
    Tui_app.render_lines ~color:false ~width:80 ~height:24 state
  in
  let row =
    List.mapi (fun i l -> (i, l)) lines
    |> List.find (fun (_, l) -> contains l "+ Thought")
    |> fst
  in
  let state, _ =
    Tui_app.step_term_event state (`Mouse (`Press `Left, (5, row), []))
  in
  let state, _ =
    Tui_app.step_term_event state (`Mouse (`Release, (5, row), []))
  in
  assert (state.live.expanded_reasoning_groups = keys);
  assert (contains (lines_text state) "body one");
  print_endline "test_tui8 ok"
