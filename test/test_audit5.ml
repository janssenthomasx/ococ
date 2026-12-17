open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let strip_ansi s =
  let buf = Buffer.create (String.length s) in
  let rec go i =
    if i < String.length s then
      if s.[i] = '\027' then
        let rec skip j =
          if j < String.length s && not (s.[j] >= '@' && s.[j] <= '~') then
            skip (j + 1)
          else j + 1
        in
        go (skip (i + 2))
      else begin
        Buffer.add_char buf s.[i];
        go (i + 1)
      end
  in
  go 0;
  Buffer.contents buf

let find_col line needle =
  let line = strip_ansi line in
  let h = String.length line and n = String.length needle in
  let rec go i =
    if i + n > h then -1
    else if String.sub line i n = needle then Tui.text_width (String.sub line 0 i)
    else go (i + 1)
  in
  go 0

let free_models =
  [
    {
      Tui_dialog.provider_id = "opencode";
      provider_name = "OpenCode";
      model_id = "big-pickle";
      name = "Big Pickle";
      favorite = false;
      free = true; detail_text = None; recent_rank = None; favorite_rank = None;
    };
    {
      Tui_dialog.provider_id = "opencode";
      provider_name = "OpenCode";
      model_id = "muse-ember-1.1-free";
      name = "Muse Ember 1.1 Free";
      favorite = false;
      free = true; detail_text = None; recent_rank = None; favorite_rank = None;
    };
  ]

let make_app ?(history = false) () =
  let session = Session.create_new () in
  if history then Session.add_user session "hi";
  let tui =
    Tui.create ~agent:"build" ~model:"big-pickle" ~provider:"opencode"
      ~model_label:"Big Pickle" ~provider_label:"OpenCode"
      ~directory:"/tmp/audit5/proj" session
  in
  let tabs =
    Tui_sidebar.create_tabs
      [ Tui_sidebar.make_tab (Session.id session) ]
      (Session.id session)
  in
  Tui_app.create ~width:120 ~height:40 ~models:free_models ~tabs tui

let () =
  (* home 120x40 matches original: logo col41 rows15-18 (1-based),
     prompt col23 rows21-25, prompt footer row26 location left,
     version row39 right, no tab strip *)
  let state = make_app () in
  let layout = Tui_app.layout state in
  assert (layout.tabs_width = 0);
  assert (not layout.tabs_horizontal);
  assert (layout.sidebar_width = 0);
  assert (layout.content_width = 120);
  let lines = Tui_app.render_lines ~color:false ~width:120 ~height:40 state in
  assert (List.length lines = 40);
  assert (find_col (List.nth lines 15) "█▀▀█" = 41);
  assert (contains (List.nth lines 21) "Ask anything");
  assert (find_col (List.nth lines 20) "┃" = 23);
  let footer = List.nth lines 25 in
  assert (find_col footer "/tmp/audit5/proj" = 23);
  assert (contains footer "shift+tab agents");
  assert (find_col footer "shift+tab" > find_col footer "/tmp/audit5/proj");
  assert (contains (List.nth lines 38) "2.5.1");
  assert (String.trim (List.nth lines 39) = "");
  assert (not (contains (String.concat "\n" lines) "Untitled session"));
  (* session: horizontal strip row1, prompt rows34-38, footer 39,
     blank 40; sidebar auto only wider than 120 *)
  let state = make_app ~history:true () in
  let layout = Tui_app.layout state in
  assert layout.tabs_horizontal;
  assert (layout.tabs_width = 0);
  assert (layout.sidebar_width = 0);
  let lines = Tui_app.render_lines ~color:false ~width:120 ~height:40 state in
  assert (List.length lines = 40);
  assert (contains (List.nth lines 0) "New session");
  assert (contains (List.nth lines 0) "+");
  assert (contains (List.nth lines 3) "hi");
  assert (contains (List.nth lines 36) "Build");
  assert (contains (List.nth lines 38) "/tmp/audit5/proj");
  assert (String.trim (List.nth lines 39) = "");
  (* footer branch label from .git/HEAD *)
  let dir = Filename.temp_file "audit5" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  Unix.mkdir (Filename.concat dir ".git") 0o755;
  let oc = open_out (Filename.concat dir ".git/HEAD") in
  output_string oc "ref: refs/heads/master\n";
  close_out oc;
  assert (Tui.git_branch dir = Some "master");
  let tui =
    Tui.create ~directory:dir ~color_enabled:false (Session.create_new ())
  in
  let footer = Tui.footer_line ~color:false ~width:120 tui in
  let shown =
    Tui_util.abbreviate_home
      ~home:(Option.value (Sys.getenv_opt "HOME") ~default:"")
      dir
    ^ ":master"
  in
  assert (contains footer shown);
  assert (find_col footer shown = 0);
  (* free-models dialog variant *)
  let dialog =
    Tui_dialog.model_dialog ~connected:false
      ~current:"opencode/big-pickle" free_models
  in
  assert (dialog.Tui_dialog.title = "Free models");
  assert (
    dialog.Tui_dialog.description
    = Some "Connect a provider for access to more models");
  assert (dialog.Tui_dialog.title_placeholder = "Search");
  assert (
    List.mem ("connect provider", "ctrl+a") dialog.Tui_dialog.footer_actions);
  let dialog = Tui_dialog.model_dialog ~connected:true free_models in
  assert (dialog.Tui_dialog.title = "Select model");
  (* mini colors + display labels *)
  let options =
    {
      Mini.default_options with
      directory = "/tmp/audit5/proj";
      version = "2.5.1";
      model = Some "opencode/big-pickle";
    }
  in
  let mini = Mini.create ~options (Session.create "ses_audit5") in
  let view = Mini.render ~width:120 ~height:24 mini in
  assert (contains view "\027[");
  assert (contains (strip_ansi view) "oc mini v2.5.1");
  assert (contains (strip_ansi view) "Build");
  assert (contains (strip_ansi view) "Big Pickle");
  assert (contains (strip_ansi view) "OpenCode");
  assert (contains (strip_ansi view) "ctrl+p menu");
  print_endline "test_audit5 ok"
