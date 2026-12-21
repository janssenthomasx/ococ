let esc s = String.concat "" (List.init (String.length s) (fun i -> match s.[i] with '\\' -> "\\\\" | '\n' -> "\\n" | '\r' -> "\\r" | c when Char.code c < 32 || Char.code c >= 127 -> Printf.sprintf "\\x%02x" (Char.code c) | c -> String.make 1 c))
let () =
  Printf.printf "widths %d %d %d %d %d\n" Tui_sidebar.sidebar_width Tui_sidebar.tabs_compact_width Tui_sidebar.sidebar_max_width Tui_sidebar.content_min_width Tui_sidebar.panel_split_min_width;
  Printf.printf "fit %b %b %d %d\n" (Tui_sidebar.tabs_fit_vertically 3) (Tui_sidebar.tabs_fit_vertically ~width:5 20) (Tui_sidebar.clamp_tabs_width 100 3) (Tui_sidebar.clamp_pane_width 10 100);
  Printf.printf "wrap %s\n" (String.concat "|" (Tui_sidebar.wrap 10 "hello world from sidebar"));
  Printf.printf "group %s %s\n" (Tui_sidebar.group_thousands 1234567) (Tui_sidebar.money 12.5);
  Printf.printf "todo %s %s %s\n" (Tui_sidebar.todo_marker Tui_sidebar.Pending) (Tui_sidebar.todo_marker Tui_sidebar.In_progress) (Tui_sidebar.todo_marker Tui_sidebar.Completed);
  Printf.printf "mcp %s %s %s\n" (Tui_sidebar.mcp_status_label Tui_sidebar.Connected) (Tui_sidebar.mcp_status_label Tui_sidebar.Failed) (Tui_sidebar.mcp_status_label Tui_sidebar.Needs_auth);
  let sidebar = Tui_sidebar.create_sidebar ~title:"My session" ~tokens:12345 ~cost:1.25 ~directory:"/proj" () in
  let lines = Tui_sidebar.render_sidebar ~color:false ~width:42 ~height:20 sidebar in
  Printf.printf "sidebar %d %s\n" (List.length lines) (esc (String.concat "|" lines));
  let tab1 = Tui_sidebar.make_tab ~title:"First" "ses_1" in
  let tab2 = Tui_sidebar.make_tab ~busy:true "ses_2" in
  Printf.printf "tabs %s %s %s\n" (Tui_sidebar.tab_title tab1) (Tui_sidebar.tab_title tab2) (esc (Tui_sidebar.tab_marker tab2));
  Printf.printf "dedupe %d\n" (List.length (Tui_sidebar.dedupe_tabs [tab1; tab2; tab1]));
  let tabs = Tui_sidebar.open_tab [tab1] tab2 in
  Printf.printf "open %d %s\n" (List.length tabs) (String.concat "," (List.map (fun (t:Tui_sidebar.tab) -> t.session_id) tabs));
  Printf.printf "close %d\n" (List.length (fst (Tui_sidebar.close_tab tabs "ses_1")));
  Printf.printf "cycle %s\n" (match Tui_sidebar.cycle_tab tabs "ses_1" 1 with Some tab -> tab.session_id | None -> "none");
  let history = Tui_sidebar.record_history Tui_sidebar.empty_history "ses_1" in
  Printf.printf "history %d %d\n" (List.length history.entries) history.index;
  let state = Tui_sidebar.create_tabs ~color_enabled:false [tab1; tab2] "ses_1" in
  let rendered = Tui_sidebar.render_tabs ~color:false ~width:42 ~height:10 state in
  Printf.printf "render-tabs %d %s\n" (List.length rendered) (esc (String.concat "|" rendered));
  ()
