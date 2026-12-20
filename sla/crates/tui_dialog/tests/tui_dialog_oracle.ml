(* Differential oracle for the tui_dialog crate. Compiles the
   real lib/tui_dialog.ml (oracle_src copy with Unix.localtime /
   gettimeofday routed to the scripted Host) against real
   tui_theme / fuzzy / tui_keybind and verbatim-slice tui_util.
   Output mirrors tui_dialog_harness.sla line for line. *)

let esc s =
  let b = Buffer.create (String.length s + 8) in
  Buffer.add_string b (string_of_int (String.length s));
  Buffer.add_char b ':';
  String.iter
    (fun c ->
      let n = Char.code c in
      if n >= 32 && n <= 126 && c <> '\\' then Buffer.add_char b c
      else if c = '\\' then Buffer.add_string b "\\\\"
      else Buffer.add_string b (Printf.sprintf "\\x%02x" n))
    s;
  Buffer.contents b

let b01 b = if b then "1" else "0"
let opt_esc = function Some s -> esc s | None -> "-"

let color_canon (c : Tui_theme.color) =
  Printf.sprintf "%d,%d,%d,%d" c.r c.g c.b c.a

let opt_color = function Some c -> color_canon c | None -> "-"

let strs_canon ss = "[" ^ String.concat "," (List.map esc ss) ^ "]"

let item_canon (it : Tui_dialog.item) =
  Printf.sprintf
    "(%s,%s,%s,%s,%s,%s,%s,%s,%s,%s,%s,%s,%s,%s,%s,%s,%s,%s,%s)"
    (esc it.value) (esc it.title) (opt_esc it.description)
    (opt_esc it.search_description) (opt_esc it.footer)
    (opt_esc it.search_footer) (opt_esc it.category)
    (esc it.search_text) (b01 it.current) (b01 it.disabled)
    (b01 it.suggested) (b01 it.footer_danger)
    (b01 it.footer_selected_only) (strs_canon it.details)
    (opt_esc it.detail) (opt_esc it.gutter) (b01 it.footer_warning)
    (opt_color it.row_bg) (opt_color it.row_fg)

let items_canon items =
  "[" ^ String.concat "," (List.map item_canon items) ^ "]"

let values_canon items =
  "[" ^ String.concat "," (List.map (fun it -> esc it.Tui_dialog.value) items) ^ "]"

let kind_canon = function
  | Tui_dialog.Commands -> "Commands"
  | Tui_dialog.Model -> "Model"
  | Tui_dialog.Agent -> "Agent"
  | Tui_dialog.Sessions -> "Sessions"

let size_canon = function
  | Tui_dialog.Medium -> "Medium"
  | Tui_dialog.Large -> "Large"
  | Tui_dialog.Xlarge -> "Xlarge"

let pairs_canon ps =
  "["
  ^ String.concat ","
      (List.map (fun (a, b) -> "(" ^ esc a ^ "," ^ esc b ^ ")") ps)
  ^ "]"

let state_canon (st : Tui_dialog.state) =
  Printf.sprintf
    "kind=%s title=%s ph=%s options=%s filter=%s selected=%d current=%s flat=%s thr=%Ld size=%s fa=%s fsec=%d nav=%s soff=%d srev=%s desc=%s sit=%s rf=%s ev=%s nmv=%s ee=%s skip=%s buttons=%s ftext=%s hide=%s centered=%s fit=%s nd=%s color=%s"
    (kind_canon st.kind) (esc st.title) (esc st.title_placeholder)
    (items_canon st.options) (esc st.filter) st.selected
    (opt_esc st.current) (b01 st.flat)
    (Int64.bits_of_float st.filter_threshold)
    (size_canon st.size) (pairs_canon st.footer_actions)
    st.footer_secondary (b01 st.navigated) st.scroll_offset
    (b01 st.scroll_reveal) (opt_esc st.description)
    (b01 st.search_in_title) (b01 st.render_filter)
    (opt_esc st.empty_view) (opt_esc st.no_match_view)
    (b01 st.empty_error) (b01 st.skip_filter)
    (strs_canon st.buttons) (opt_esc st.footer_text)
    (b01 st.hide_list) (b01 st.centered) (b01 st.fit)
    (b01 st.new_designs) (b01 st.color_enabled)

let state_short (st : Tui_dialog.state) =
  Printf.sprintf "sel=%d filter=%s nav=%s soff=%d srev=%s vis=%s" st.selected
    (esc st.filter) (b01 st.navigated) st.scroll_offset
    (b01 st.scroll_reveal)
    (values_canon (Tui_dialog.visible_options st))

let action_canon = function
  | Tui_dialog.Continue -> "Continue"
  | Tui_dialog.Close -> "Close"
  | Tui_dialog.Select v -> "Select(" ^ esc v ^ ")"

let mouse_action_canon = function
  | Tui_dialog.Mouse_continue -> "MContinue"
  | Tui_dialog.Mouse_close -> "MClose"
  | Tui_dialog.Mouse_select v -> "MSelect(" ^ esc v ^ ")"
  | Tui_dialog.Mouse_footer i -> Printf.sprintf "MFooter(%d)" i

let layout_canon (l : Tui_dialog.layout) =
  Printf.sprintf
    "bx=%d by=%d bw=%d hy=%d hh=%d ly=%d lh=%d soff=%d dy=%s dh=%d fy=%s bh=%d tight=%s"
    l.box_x l.box_y l.box_width l.header_y l.header_height l.list_y
    l.list_height l.scroll_offset
    (match l.detail_y with Some v -> string_of_int v | None -> "-")
    l.detail_height
    (match l.footer_y with Some v -> string_of_int v | None -> "-")
    l.box_height (b01 l.tight)

let log_canon () = strs_canon (Host.entries ())

(* ---- shared builders ---- *)

let mk ?description ?search_description ?footer ?search_footer ?category
    ?(search_text = "") ?(current = false) ?(disabled = false)
    ?(suggested = false) ?(footer_danger = false)
    ?(footer_selected_only = false) ?(details = []) ?detail ?gutter
    ?(footer_warning = false) ?row_bg ?row_fg value title =
  Tui_dialog.make_item ?description ?search_description ?footer
    ?search_footer ?category ~search_text ~current ~disabled ~suggested
    ~footer_danger ~footer_selected_only ~details ?detail ?gutter
    ~footer_warning ?row_bg ?row_fg ~value ~title ()

let items_a =
  [
    mk ~category:"Fruit" ~description:"red fruit" ~footer:"f1"
      ~search_text:"apple orchard" "apple" "Apple";
    mk ~category:"Fruit" ~search_description:"yellow" ~suggested:true
      "banana" "Banana";
    mk ~category:"Veg" ~disabled:true "carrot" "Carrot";
    mk ~category:"Veg" ~details:[ "line one"; "line two" ]
      ~detail:"Carrot detail text here" "cabbage" "Cabbage";
    mk ~current:true "date" "Date";
    mk ~category:"Fruit" ~footer:"*" ~search_footer:"star"
      "elderberry" "Elderberry";
    mk ~footer_danger:true ~footer:"limit!" "fig" "Fig";
    mk ~footer_selected_only:true ~footer:"selonly" "grape" "Grape";
    mk ~gutter:"✓" "honeydew" "Honeydew";
  ]

let models_a : Tui_dialog.model_entry list =
  let m provider_id provider_name model_id name favorite free detail_text
      recent_rank favorite_rank : Tui_dialog.model_entry =
    {
      provider_id;
      provider_name;
      model_id;
      name;
      favorite;
      free;
      detail_text;
      recent_rank;
      favorite_rank;
    }
  in
  [
    m "opencode" "OpenCode" "big-pickle" "Big Pickle" false true
      (Some "Free flagship") None None;
    m "opencode" "OpenCode" "gpt-x" "GPT X" true false None (Some 2)
      (Some 1);
    m "opencode-go" "Go" "go-1" "Go One" false false None (Some 0) None;
    m "anthropic" "Anthropic" "claude-a" "Claude A" true false
      (Some "200k ctx") None (Some 0);
    m "anthropic" "Anthropic" "claude-b" "Claude B" false false None
      (Some 1) None;
    m "opencode" "OpenCode" "deepseek-v4.1-flash-free" "DeepSeek Flash"
      false true None (Some 3) None;
    m "zeta" "Zeta" "z-1" "Zeta One" false true None None None;
  ]

let sessions_a : Tui_dialog.session_entry list =
  let s id title directory project_id parent_id archived updated_ms =
    Tui_dialog.make_session_entry ~directory ~project_id ?parent_id
      ~archived ~updated_ms ~id ~title ()
  in
  [
    s "ses_aaa" "Alpha session" "/work/alpha" "p1" None false
      1700000000000L;
    s "ses_bbb" "Beta session" "/work/beta" "p2" None false
      1700003600000L;
    s "ses_ccc" "Child session" "/work/alpha" "p1" (Some "ses_aaa")
      false 1700007200000L;
    s "ses_ddd" "Archived session" "/work/alpha" "p1" None true
      1700010800000L;
    s "ses_eee" "alpha older" "/other" "p9" None false 1699900000000L;
  ]

let ses_id_26 = "ses_" ^ String.make 26 'a'

let state_a () =
  Tui_dialog.create ~kind:Tui_dialog.Agent ~title:"Pick"
    ~title_placeholder:"Search" items_a

(* ---- sections ---- *)

let sec_widths () =
  print_endline "SEC widths";
  Printf.printf "W %d %d %d %d %d\n"
    (Tui_dialog.dialog_width Tui_dialog.Medium)
    (Tui_dialog.dialog_width Tui_dialog.Large)
    (Tui_dialog.dialog_width Tui_dialog.Xlarge)
    Tui_dialog.dialog_inset Tui_dialog.dialog_list_inset

let sec_items () =
  print_endline "SEC items";
  Printf.printf "DEF %s\n" (item_canon (mk "v" "T"));
  let full =
    mk ~description:"d" ~search_description:"sd" ~footer:"f"
      ~search_footer:"sf" ~category:"c" ~search_text:"st" ~current:true
      ~disabled:true ~suggested:true ~footer_danger:true
      ~footer_selected_only:true ~details:[ "x"; "y" ] ~detail:"det"
      ~gutter:"g" ~footer_warning:true
      ~row_bg:{ Tui_theme.r = 1; g = 2; b = 3; a = 4 }
      ~row_fg:{ Tui_theme.r = 5; g = 6; b = 7; a = 8 }
      "v" "T"
  in
  Printf.printf "FULL %s\n" (item_canon full);
  Printf.printf "GROUP %s\n" (values_canon (Tui_dialog.group_order items_a));
  Printf.printf "GROUP0 %s\n" (values_canon (Tui_dialog.group_order []));
  let dup =
    [ mk ~category:"B" "1" "one"; mk ~category:"A" "2" "two";
      mk ~category:"B" "3" "three"; mk "4" "four"; mk ~category:"A" "5" "five" ]
  in
  Printf.printf "GROUPD %s\n" (values_canon (Tui_dialog.group_order dup))

let sec_create () =
  print_endline "SEC create";
  let show label st =
    Printf.printf "CREATE %s %s\n" label (state_canon st)
  in
  show "none" (state_a ());
  show "cur"
    (Tui_dialog.create ~current:"cabbage" ~kind:Tui_dialog.Agent
       ~title:"Pick" ~title_placeholder:"Search" items_a);
  show "cur-disabled"
    (Tui_dialog.create ~current:"carrot" ~kind:Tui_dialog.Agent
       ~title:"Pick" ~title_placeholder:"Search" items_a);
  show "cur-missing"
    (Tui_dialog.create ~current:"nope" ~kind:Tui_dialog.Agent
       ~title:"Pick" ~title_placeholder:"Search" items_a);
  show "full"
    (Tui_dialog.create ~flat:true ~filter_threshold:0.5
       ~size:Tui_dialog.Xlarge
       ~footer_actions:[ ("go", "ctrl+g"); ("stop", "") ]
       ~footer_secondary:1 ~description:"desc here"
       ~search_in_title:true ~render_filter:false
       ~empty_view:"nothing" ~no_match_view:"nope" ~empty_error:true
       ~skip_filter:true ~buttons:[ "OK"; "Cancel" ]
       ~footer_text:"foot" ~hide_list:true ~centered:true ~fit:true
       ~new_designs:false ~color_enabled:false
       ~kind:Tui_dialog.Sessions ~title:"T" ~title_placeholder:"P"
       items_a)

let sec_fuzzy () =
  print_endline "SEC fuzzy";
  let pairs =
    [
      ("alp", "Apple"); ("", "Apple"); ("alp", ""); ("a b", "Alpha Beta");
      ("xyz", "Apple"); ("cafe", "Café"); ("CAFÉ", "cafe");
      ("ses", "Sessions"); ("mdl", "model.list"); ("a", "banana");
      ("ban", "Banana"); ("e", "Elderberry"); ("oo", "foobar");
      ("fb", "FooBar"); ("  sp  ", "space"); ("two words", "two other words");
      ("İ", "istanbul"); ("strasse", "Straße"); ("Ω", "ωμέγα");
    ]
  in
  List.iter
    (fun (n, h) ->
      let r =
        match Tui_dialog.fuzzy_score n h with
        | Some f -> Printf.sprintf "%Ld" (Int64.bits_of_float f)
        | None -> "-"
      in
      Printf.printf "FS %s %s %s\n" (esc n) (esc h) r)
    pairs

let sec_visible () =
  print_endline "SEC visible";
  let show label st =
    Printf.printf "VIS %s %s SEL %s EMPTY %s\n" label
      (values_canon (Tui_dialog.visible_options st))
      (match Tui_dialog.selected_option st with
       | Some it -> esc it.value
       | None -> "-")
      (esc (Tui_dialog.empty_message st))
  in
  let base = state_a () in
  show "agent-empty" base;
  show "agent-alp" { base with filter = "alp" };
  show "agent-a" { base with filter = "a" };
  show "agent-zzz" { base with filter = "zzz" };
  show "agent-spaces" { base with filter = "red fruit" };
  show "agent-flat" { base with filter = "a"; flat = true };
  show "agent-thr" { base with filter = "a"; filter_threshold = 0.9 };
  show "agent-skip" { base with filter = "alp"; skip_filter = true };
  show "agent-norender" { base with filter = "alp"; render_filter = false };
  show "agent-sel-oob" { base with selected = 99 };
  show "agent-sel-neg" { base with selected = -3 };
  show "empty-list"
    (Tui_dialog.create ~kind:Tui_dialog.Agent ~title:"T"
       ~title_placeholder:"P" []);
  show "empty-list-filter"
    {
      (Tui_dialog.create ~kind:Tui_dialog.Agent ~title:"T"
         ~title_placeholder:"P" [])
      with
      filter = "x";
    };
  let cmds =
    Tui_dialog.create ~kind:Tui_dialog.Commands ~title:"Commands"
      ~title_placeholder:"Search"
      [
        mk ~category:"Session" ~suggested:true "session.list" "Switch";
        mk ~category:"Agent" ~suggested:true "model.list" "Model";
        mk ~category:"System" "setting:theme" "Theme setting";
        mk ~category:"Session" "session:ses_x" "A session";
        mk ~category:"System" ~suggested:true "opencode.settings"
          "Settings";
        mk ~category:"Help" "help.show" "Help";
        mk ~suggested:true "zzz.custom" "Custom";
      ]
  in
  show "cmd-empty" cmds;
  show "cmd-filter" { cmds with filter = "set" };
  show "cmd-filter-flat" { cmds with filter = "s"; flat = true };
  let model_st =
    Tui_dialog.create ~kind:Tui_dialog.Model ~title:"Select model"
      ~title_placeholder:"Search"
      [
        mk ~search_description:"Anthropic" ~footer:"*" "a/claude" "Claude";
        mk ~search_description:"OpenAI" "o/gpt" "GPT";
        mk ~search_description:"Anthropic" "a/claude2" "Claude Two";
      ]
  in
  show "model-cl" { model_st with filter = "cl" };
  show "model-anth" { model_st with filter = "anthropic" };
  let free_st = { model_st with title = "Free models" } in
  show "model-free-anth" { free_st with filter = "anthropic" };
  show "model-free-cl" { free_st with filter = "cl" }

let sec_commands () =
  print_endline "SEC commands";
  Printf.printf "NCMD %d\n" (List.length Tui_dialog.default_commands);
  List.iter
    (fun (c : Tui_dialog.command) ->
      Printf.printf "CMD %s %s %s %s %s %s %s %s %s %s %d %s %s %s\n"
        (esc c.id) (esc c.title) (esc c.group) (opt_esc c.description)
        (esc c.shortcut) (b01 c.suggested) (b01 c.palette)
        (b01 c.enabled) (b01 c.bind_disabled) (esc c.layer_mode)
        c.layer_priority (b01 c.layer_enabled)
        (b01 c.layer_target_active) (b01 c.key_only))
    Tui_dialog.default_commands;
  Printf.printf "SESSONLY %s\n" (strs_canon Tui_dialog.session_only_commands);
  let custom =
    Tui_dialog.make_command ~description:"d" ~shortcut:"ctrl+z"
      ~suggested:true ~palette:false ~enabled:false ~bind_disabled:true
      ~layer_mode:"modal" ~layer_priority:3 ~layer_enabled:false
      ~layer_target_active:false ~key_only:true ~id:"x.y" ~title:"XY"
      ~group:"G" ()
  in
  Printf.printf "CUSTOM %s %s %s %s %d %s\n" (esc custom.id)
    (b01 custom.enabled) (esc custom.layer_mode) (b01 custom.key_only)
    custom.layer_priority (b01 custom.layer_target_active)

let sec_parse () =
  print_endline "SEC parse";
  let cases =
    [
      "@session:" ^ ses_id_26; "  @session:" ^ ses_id_26 ^ "  ";
      "@session:ses_short"; "@session:ses_" ^ String.make 25 'a';
      "@session:ses_" ^ String.make 27 'a';
      "@session:ses_" ^ String.make 25 'a' ^ "!";
      ses_id_26; "ses_short"; "ses_" ^ String.make 30 'b';
      "ses_has space in it xxxxx"; "  " ^ ses_id_26 ^ " "; ""; "x";
      "ses_" ^ String.make 17 'c'; "ses_" ^ String.make 16 'c';
      "@session:xyz_" ^ String.make 26 'a';
    ]
  in
  List.iter
    (fun t ->
      Printf.printf "PARSE %s %s\n" (esc t)
        (opt_esc (Tui_dialog.parse_session_id t)))
    cases;
  let ps label filter =
    Printf.printf "PSID %s %s\n" label
      (opt_esc (Tui_dialog.palette_session_id ~sessions:sessions_a filter))
  in
  ps "exact-local" "ses_aaa";
  ps "mention" ("@session:" ^ ses_id_26);
  ps "raw" ses_id_26;
  ps "none" "hello";
  ps "empty" "";
  ps "trim-local" "  ses_bbb ";
  let tc label limit text =
    Printf.printf "TC %s %s\n" label (esc (Tui_dialog.truncate_chars limit text))
  in
  tc "ascii" 3 "abcdef";
  tc "exact" 3 "abc";
  tc "cjk" 3 "你好世界";
  tc "cjk2" 4 "你好世界";
  tc "emoji" 3 "a😀b";
  tc "zero" 0 "abc";
  tc "comb" 2 "ééé"

let sec_palette () =
  print_endline "SEC palette";
  let show label st =
    Printf.printf "PAL %s %s\n" label (state_canon st);
    Printf.printf "PALVIS %s %s\n" label
      (values_canon (Tui_dialog.visible_options st))
  in
  show "default" (Tui_dialog.command_palette ());
  show "home" (Tui_dialog.command_palette ~home:true ());
  show "rich"
    (Tui_dialog.command_palette ~has_sessions:true ~connected:true
       ~has_variants:true ~filter:"mod" ());
  show "session-exact"
    (Tui_dialog.command_palette ~sessions:sessions_a ~filter:"ses_aaa"
       ());
  show "session-mention"
    (Tui_dialog.command_palette ~sessions:sessions_a
       ~projects:[ ("p1", Some "Alpha Proj", Some "/work/alpha") ]
       ~filter:("@session:" ^ ses_id_26) ~searching:true ());
  let remote =
    Tui_dialog.make_session_entry ~directory:"/r/dir" ~project_id:"p9"
      ~archived:true ~id:ses_id_26 ~title:"Remote One" ()
  in
  show "session-remote"
    (Tui_dialog.command_palette ~sessions:sessions_a
       ~projects:[ ("p9", Some "Remote Proj", Some "/r/other") ]
       ~filter:ses_id_26 ~remote_session:remote ());
  show "session-searching"
    (Tui_dialog.command_palette ~sessions:sessions_a ~filter:ses_id_26
       ~searching:true ());
  let settings : Tui_dialog.palette_setting list =
    [
      {
        setting_id = "theme";
        setting_title = "Theme";
        setting_category = "Appearance";
        setting_keywords = [ "color"; "dark" ];
      };
      {
        setting_id = "editor.tab";
        setting_title = "Tab size";
        setting_category = "Editor";
        setting_keywords = [];
      };
    ]
  in
  show "settings"
    (Tui_dialog.command_palette ~settings ~filter:"dark" ());
  show "settings-empty" (Tui_dialog.command_palette ~settings ());
  show "custom-cmds"
    (Tui_dialog.command_palette
       ~commands:
         [
           Tui_dialog.make_command ~id:"command.palette.show"
             ~title:"Palette" ~group:"System" ();
           Tui_dialog.make_command ~shortcut:"ctrl+q" ~suggested:true
             ~id:"my.cmd" ~title:"My Cmd" ~group:"Mine" ();
           Tui_dialog.make_command ~palette:false ~id:"hidden.cmd"
             ~title:"Hidden" ~group:"Mine" ();
         ]
       ())

let sec_model () =
  print_endline "SEC model";
  let show label st =
    Printf.printf "MODEL %s %s\n" label (state_canon st);
    Printf.printf "MODELVIS %s %s\n" label
      (values_canon (Tui_dialog.visible_options st))
  in
  show "free" (Tui_dialog.model_dialog ~connected:false models_a);
  show "free-cur"
    (Tui_dialog.model_dialog ~connected:false ~current:"opencode/gpt-x"
       models_a);
  show "connected" (Tui_dialog.model_dialog models_a);
  show "connected-filter"
    {
      (Tui_dialog.model_dialog models_a) with
      filter = "claude";
    };
  show "connected-cur"
    (Tui_dialog.model_dialog ~current:"anthropic/claude-a" models_a);
  show "integration"
    (Tui_dialog.model_dialog ~integration_id:"anthropic"
       ~integration_name:"Anthropic Models" models_a);
  show "integration-empty-name"
    (Tui_dialog.model_dialog ~integration_id:"x" ~integration_name:""
       models_a);
  show "discovering" (Tui_dialog.model_dialog ~discovering:true []);
  show "notconn-integration"
    (Tui_dialog.model_dialog ~connected:false ~integration_id:"z"
       models_a);
  show "agent"
    (Tui_dialog.agent_dialog ~current:"build"
       [ ("build", Some "Build agent"); ("plan", None); ("explore", Some "Explore") ])

let sec_dates () =
  print_endline "SEC dates";
  let mss =
    [
      0L; 86400000L; -86400000L; 1700000000000L; 951782400000L;
      4102444800000L; -2208988800000L; 86399000L; 1709164800000L;
    ]
  in
  List.iter
    (fun offset ->
      Host.reset ~now_ms:1700000000000L ~now_sec:1700000000.0
        ~tz_offset:offset;
      List.iter
        (fun ms ->
          Printf.printf "DATE %d %Ld %s %s\n" offset ms
            (esc
               (Tui_dialog.session_date_category ~now_ms:1700000000000L
                  ms))
            (esc (Tui_dialog.locale_datetime (Int64.to_float ms))))
        mss;
      Printf.printf "DATELOG %d %s\n" offset (log_canon ()))
    [ 0; 28800; -18000; 3600; -3600 ];
  let contains label h n =
    Printf.printf "CONTAINS %s %s\n" label
      (b01 (Tui_dialog.session_contains h n))
  in
  contains "basic" "Alpha Session" "alpha";
  contains "empty-needle" "abc" "";
  contains "miss" "abc" "d";
  contains "longer" "ab" "abc";
  contains "exact" "abc" "abc";
  let matches label q s =
    Printf.printf "MATCH %s %s\n" label (b01 (Tui_dialog.session_matches q s))
  in
  let s0 = List.hd sessions_a in
  matches "empty" "" s0;
  matches "title" "alpha" s0;
  matches "id" "SES_AA" s0;
  matches "miss" "zzz" s0;
  matches "trim" "  alpha  " s0

let sec_sessions () =
  print_endline "SEC sessions";
  let show label items =
    Printf.printf "SESSOPT %s %s LOG %s\n" label (items_canon items)
      (log_canon ())
  in
  let run label f =
    Host.reset ~now_ms:1700000000000L ~now_sec:1700000000.0 ~tz_offset:0;
    show label (f ())
  in
  run "basic" (fun () ->
      Tui_dialog.session_options ~directory:"/work/alpha"
        ~project_id:"p1" ~filter:"" sessions_a);
  run "all" (fun () ->
      Tui_dialog.session_options ~all_projects:true ~directory:"/work/alpha"
        ~project_id:"p1" ~filter:"" sessions_a);
  run "filter" (fun () ->
      Tui_dialog.session_options ~directory:"/work/alpha"
        ~project_id:"p1" ~filter:"alpha" sessions_a);
  run "exact-child" (fun () ->
      Tui_dialog.session_options ~directory:"/work/alpha"
        ~project_id:"p1" ~filter:"ses_ccc" sessions_a);
  run "exact-archived" (fun () ->
      Tui_dialog.session_options ~directory:"/work/alpha"
        ~project_id:"p1" ~filter:"ses_ddd" sessions_a);
  run "pins" (fun () ->
      Tui_dialog.session_options ~tabs_enabled:false
        ~pinned:[ "ses_bbb"; "ses_aaa"; "ses_missing"; "ses_ccc" ]
        ~directory:"/work/alpha" ~project_id:"p1" ~filter:"" sessions_a);
  run "pins-filter" (fun () ->
      Tui_dialog.session_options ~tabs_enabled:false
        ~pinned:[ "ses_bbb"; "ses_aaa" ] ~directory:"/work/alpha"
        ~project_id:"p1" ~filter:"beta" sessions_a);
  run "delete" (fun () ->
      Tui_dialog.session_options ~theme:Tui_theme.default
        ~to_delete:"ses_aaa" ~directory:"/work/alpha" ~project_id:"p1"
        ~filter:"" sessions_a);
  run "delete-notheme" (fun () ->
      Tui_dialog.session_options ~to_delete:"ses_aaa"
        ~directory:"/work/alpha" ~project_id:"p1" ~filter:"" sessions_a);
  let many =
    List.init 55 (fun i ->
        Tui_dialog.make_session_entry ~directory:"/d" ~project_id:"p"
          ~updated_ms:(Int64.of_int (1700000000000 + (i * 1000)))
          ~id:(Printf.sprintf "ses_m%02d" i)
          ~title:(Printf.sprintf "S%02d" i) ())
  in
  run "limit55" (fun () ->
      Tui_dialog.session_options ~directory:"/d" ~project_id:"p"
        ~filter:"" many);
  run "limit55-exact" (fun () ->
      Tui_dialog.session_options ~directory:"/d" ~project_id:"p"
        ~filter:"ses_m00" many);
  let pins11 =
    List.init 11 (fun i -> Printf.sprintf "ses_m%02d" i)
  in
  run "pins11" (fun () ->
      Tui_dialog.session_options ~tabs_enabled:false ~pinned:pins11
        ~directory:"/d" ~project_id:"p" ~filter:"" many);
  let dlg label f =
    Host.reset ~now_ms:1700000000000L ~now_sec:1700000000.0 ~tz_offset:0;
    let st = f () in
    Printf.printf "SESSDLG %s %s LOG %s\n" label (state_canon st)
      (log_canon ())
  in
  dlg "idle" (fun () ->
      Tui_dialog.session_dialog ~directory:"/work/alpha" ~project_id:"p1"
        sessions_a);
  dlg "idle-q" (fun () ->
      Tui_dialog.session_dialog ~filter:"beta" ~directory:"/work/alpha"
        ~project_id:"p1" sessions_a);
  dlg "loading" (fun () ->
      Tui_dialog.session_dialog ~search_state:`Loading
        ~directory:"/work/alpha" ~project_id:"p1" sessions_a);
  dlg "searching" (fun () ->
      Tui_dialog.session_dialog ~search_state:`Searching ~filter:"x"
        ~directory:"/work/alpha" ~project_id:"p1" sessions_a);
  dlg "error" (fun () ->
      Tui_dialog.session_dialog ~search_state:`Error
        ~directory:"/work/alpha" ~project_id:"p1" sessions_a);
  dlg "error-q" (fun () ->
      Tui_dialog.session_dialog ~search_state:`Error ~filter:"x"
        ~directory:"/work/alpha" ~project_id:"p1" sessions_a);
  dlg "named" (fun () ->
      Tui_dialog.session_dialog ~project_name:"Alpha" ~selected:99
        ~navigated:true ~current:"ses_bbb" ~directory:"/work/alpha"
        ~project_id:"p1" sessions_a);
  dlg "allproj" (fun () ->
      Tui_dialog.session_dialog ~all_projects:true
        ~project_name:"Alpha" ~directory:"/work/alpha" ~project_id:"p1"
        sessions_a);
  dlg "notabs" (fun () ->
      Tui_dialog.session_dialog ~tabs_enabled:false
        ~pinned:[ "ses_bbb" ] ~directory:"/work/alpha" ~project_id:"p1"
        sessions_a)

let sec_keys () =
  print_endline "SEC keys";
  let strip_cases =
    [ "suggested:model.list"; "model.list"; "suggested:"; "suggested:x";
      "suggeste"; "" ]
  in
  List.iter
    (fun v -> Printf.printf "STRIP %s %s\n" (esc v) (esc (Tui_dialog.strip_suggested v)))
    strip_cases;
  let base = state_a () in
  List.iter
    (fun d ->
      Printf.printf "MOVE %d %s\n" d
        (state_short (Tui_dialog.move base d)))
    [ 1; -1; 10; -10; 3; -3; 100 ];
  Printf.printf "MOVESEL %s\n"
    (state_short (Tui_dialog.move { base with selected = 5 } 1));
  Printf.printf "MOVESEL2 %s\n"
    (state_short (Tui_dialog.move { base with selected = 5 } 10));
  Printf.printf "MOVEEMPTY %s\n"
    (state_short
       (Tui_dialog.move
          (Tui_dialog.create ~kind:Tui_dialog.Agent ~title:"T"
             ~title_placeholder:"P" [])
          1));
  let drop_cases =
    [ ""; "a"; "ab"; "é"; "áb"; "👨‍👩‍👧"; "🇺🇸"; "🇺🇸🇨🇦";
      "x👍🏽"; "\r\n"; "a\r\n"; "क्‍ष" ]
  in
  List.iter
    (fun s ->
      Printf.printf "DROP %s %s\n" (esc s) (esc (Tui_dialog.drop_last_char s)))
    drop_cases;
  let keys : (string * Tui_dialog.key) list =
    [
      ("esc", Escape); ("ctrlc", Ctrl_c); ("up", Up); ("down", Down);
      ("ctrlp", Ctrl_p); ("ctrln", Ctrl_n); ("pgup", Page_up);
      ("pgdn", Page_down); ("home", Home); ("end", End);
      ("enter", Enter); ("bs", Backspace); ("char-a", Char "a");
      ("char-é", Char "é"); ("left", Left); ("right", Right);
      ("ctrlr", Ctrl_r); ("ctrld", Ctrl_d); ("tab", Tab);
      ("other", Other); ("char-multi", Char "xy");
    ]
  in
  let states =
    [
      ("base", base);
      ("filter", { base with filter = "alp" });
      ("norender", { base with render_filter = false; filter = "a" });
      ("empty",
       Tui_dialog.create ~kind:Tui_dialog.Agent ~title:"T"
         ~title_placeholder:"P" []);
      ("sel2", { base with selected = 2 });
    ]
  in
  List.iter
    (fun (slabel, st) ->
      List.iter
        (fun (klabel, key) ->
          let st', action = Tui_dialog.step st key in
          Printf.printf "STEP %s %s %s %s\n" slabel klabel
            (action_canon action) (state_short st'))
        keys)
    states

let sec_bound () =
  print_endline "SEC bound";
  let base = state_a () in
  let defaults = Tui_keybind.resolve (Json.Object []) in
  let custom =
    Tui_keybind.resolve
      (Json.Object
         [
           ( "keybinds",
             Json.Object
               [
                 ("dialog.select.prev", Json.String "ctrl+k");
                 ("dialog.select.submit", Json.String "none");
                 ("dialog.select.next", Json.String "<leader>n");
                 ("dialog.select.home", Json.Bool false);
               ] );
         ])
  in
  let cases =
    [
      ("up", Some "up", Tui_dialog.Other);
      ("ctrlp", Some "ctrl+p", Other);
      ("down", Some "down", Other);
      ("ctrln", Some "ctrl+n", Other);
      ("pgup", Some "pageup", Other);
      ("pgdn", Some "pagedown", Other);
      ("home", Some "home", Other);
      ("end", Some "end", Other);
      ("return", Some "return", Other);
      ("enter-alias", Some "enter", Other);
      ("escape", Some "escape", Escape);
      ("ctrlk", Some "ctrl+k", Other);
      ("n", Some "n", Char "n");
      ("none", None, Up);
      ("none-char", None, Char "z");
      ("UP-case", Some "UP", Other);
    ]
  in
  List.iter
    (fun (blabel, bindings) ->
      List.iter
        (fun (klabel, ks, key) ->
          let st', action = Tui_dialog.step_bound bindings ks base key in
          Printf.printf "BOUND %s %s %s %s\n" blabel klabel
            (action_canon action) (state_short st'))
        cases)
    [ ("defaults", defaults); ("custom", custom) ]

let sec_global () =
  print_endline "SEC global";
  Host.reset ~now_ms:0L ~now_sec:1000.5 ~tz_offset:0;
  let leader_canon = function
    | Tui_dialog.Idle -> "Idle"
    | Tui_dialog.Leader_pending f ->
        Printf.sprintf "Pending(%Ld)" (Int64.bits_of_float f)
  in
  let gaction_canon = function
    | Tui_dialog.Open_palette -> "OpenPalette"
    | Tui_dialog.Run_command c -> "Run(" ^ esc c ^ ")"
    | Tui_dialog.Leader_armed -> "Armed"
    | Tui_dialog.Noop -> "Noop"
  in
  let run label leader key =
    let leader', action = Tui_dialog.global_step leader key in
    Printf.printf "GLOBAL %s %s %s\n" label (leader_canon leader')
      (gaction_canon action)
  in
  run "ctrlp" Idle Ctrl_p;
  run "leader" Idle (Char "\024");
  run "idle-char" Idle (Char "q");
  run "idle-up" Idle Up;
  let pending = Tui_dialog.Leader_pending 1002.5 in
  List.iter
    (fun c -> run ("leader-" ^ c) pending (Char c))
    [ "q"; "n"; "l"; "m"; "a"; "b"; "s"; "x"; "g"; "c"; "u"; "r"; "e";
      "t"; "f"; "y"; "z"; "Q"; "" ];
  run "pending-up" pending Up;
  run "pending-esc" pending Escape;
  run "pending-ctrlp" pending Ctrl_p;
  Printf.printf "GLOBALLOG %s\n" (log_canon ())

let sec_grouped () =
  print_endline "SEC grouped";
  let show label st =
    let groups = Tui_dialog.grouped st in
    Printf.printf "GROUPED %s %s\n" label
      ("["
      ^ String.concat ","
          (List.map
             (fun (cat, items) ->
               "(" ^ esc cat ^ "," ^ values_canon items ^ ")")
             groups)
      ^ "]");
    Printf.printf "FLAT %s %s\n" label (b01 (Tui_dialog.flatten st));
    List.iter
      (fun it ->
        Printf.printf "DESC %s %s %s %s %s\n" label (esc it.Tui_dialog.value)
          (opt_esc (Tui_dialog.option_description st it))
          (opt_esc (Tui_dialog.option_footer st it))
          (b01 (Tui_dialog.footer_visible ~active:true it)
          ^ b01 (Tui_dialog.footer_visible ~active:false it)))
      (Tui_dialog.visible_options st)
  in
  let base = state_a () in
  show "base" base;
  show "filter" { base with filter = "a" };
  show "flat-filter" { base with filter = "a"; flat = true };
  show "flat-empty" { base with flat = true };
  let entries_show label st =
    let entries = Tui_dialog.entries st in
    Printf.printf "ENTRIES %s %s\n" label
      ("["
      ^ String.concat ","
          (List.map
             (function
               | Tui_dialog.Category (t, f) ->
                   Printf.sprintf "C(%s,%s,%d)" (esc t) (b01 f)
                     (Tui_dialog.entry_height (Category (t, f)))
               | Tui_dialog.Option_row (i, it) ->
                   Printf.sprintf "O(%d,%s)" i (esc it.value)
               | Tui_dialog.Detail_line d -> "D(" ^ esc d ^ ")")
             entries)
      ^ "]")
  in
  entries_show "base" base;
  entries_show "flat-filter" { base with filter = "a"; flat = true };
  entries_show "empty"
    (Tui_dialog.create ~kind:Tui_dialog.Agent ~title:"T"
       ~title_placeholder:"P" []);
  let wrap label w t =
    Printf.printf "WRAP %s %d\n" label (Tui_dialog.wrap_line_count w t)
  in
  wrap "w0" 0 "hello world";
  wrap "w5" 5 "hello world foo";
  wrap "w10" 10 "hello world foo";
  wrap "nl" 5 "ab cd\nef gh";
  wrap "empty" 5 "";
  wrap "spaces" 5 "a  b   c";
  wrap "long" 3 "abcdefghij kl";
  wrap "cjk" 4 "你好 世界 你好";
  let hh label w st =
    Printf.printf "HH %s sit=%s hh=%d detail=%s hasdetail=%s\n" label
      (b01 (Tui_dialog.search_in_title st))
      (Tui_dialog.header_height ~width:w st)
      (opt_esc (Tui_dialog.detail_text st))
      (b01 (Tui_dialog.has_detail st))
  in
  hh "base" 80 base;
  hh "sit" 80 { base with search_in_title = true };
  hh "sit-norender" 80
    { base with search_in_title = true; render_filter = false };
  hh "sit-legacy" 80
    { base with search_in_title = true; new_designs = false };
  hh "desc" 80 { base with description = Some "a fairly long description text here" };
  hh "desc-narrow" 30 { base with description = Some "a fairly long description text here" };
  hh "desc-legacy" 80
    { base with description = Some "desc"; new_designs = false };
  hh "norender" 80 { base with render_filter = false };
  hh "detail-sel" 80 { base with selected = 2 };
  hh "detail-legacy" 80 { base with selected = 2; new_designs = false }

let sec_footer () =
  print_endline "SEC footer";
  let actions =
    [ ("connect", "ctrl+a"); ("favorite", "ctrl+f"); ("delete", "ctrl+d");
      ("rename", "ctrl+r"); ("plain", "") ]
  in
  let show label nd inset bw w sec acts =
    let cells =
      Tui_dialog.footer_cells ~new_designs:nd ~inset ~box_width:bw
        ~width:w ~secondary:sec acts
    in
    Printf.printf "CELLS %s %s ROWS %d\n" label
      ("["
      ^ String.concat ","
          (List.map
             (fun (i, r, x, cw) -> Printf.sprintf "(%d,%d,%d,%d)" i r x cw)
             cells)
      ^ "]")
      (Tui_dialog.footer_rows ~new_designs:nd ~inset ~box_width:bw
         ~width:w ~secondary:sec acts)
  in
  show "new" true 1 88 120 1 actions;
  show "legacy" false 1 88 120 1 actions;
  show "narrow" true 1 50 50 2 actions;
  show "narrow-legacy" false 1 50 50 2 actions;
  show "sec0" true 1 88 120 0 actions;
  show "sec-all" true 1 88 120 5 actions;
  show "sec-over" true 1 88 120 9 actions;
  show "inset0" true 0 88 120 1 actions;
  show "empty" true 1 88 120 1 [];
  show "wrap" true 1 40 80 3
    [ ("alpha action", "ctrl+a"); ("beta action", "ctrl+b");
      ("gamma", "ctrl+g"); ("ok", "return") ];
  show "wrap-legacy" false 1 40 80 3
    [ ("alpha action", "ctrl+a"); ("beta action", "ctrl+b");
      ("gamma", "ctrl+g"); ("ok", "return") ];
  List.iter
    (fun a ->
      Printf.printf "FIW %s %d\n" (esc (fst a))
        (Tui_dialog.footer_item_width a))
    actions

let sec_layout () =
  print_endline "SEC layout";
  let base = state_a () in
  let show label w h st =
    Printf.printf "LAYOUT %s %dx%d %s\n" label w h
      (layout_canon (Tui_dialog.layout ~width:w ~height:h st))
  in
  List.iter
    (fun (w, h) -> show "base" w h base)
    [ (80, 24); (40, 10); (120, 40); (20, 5); (200, 50); (61, 20);
      (59, 20); (10, 3); (1, 1); (0, 0); (500, 200) ];
  show "sit" 80 24 { base with search_in_title = true };
  show "desc" 80 24 { base with description = Some "some description" };
  show "norender" 80 24 { base with render_filter = false };
  show "hide" 80 24 { base with hide_list = true };
  show "footer" 80 24
    {
      base with
      footer_actions = [ ("go", "ctrl+g"); ("stop", "ctrl+s") ];
      footer_secondary = 1;
    };
  show "footer-text" 80 24 { base with footer_text = Some "hint" };
  show "buttons" 80 24 { base with buttons = [ "OK"; "Cancel" ] };
  show "detail" 80 24 { base with selected = 2 };
  show "centered" 80 24 { base with centered = true };
  show "fit" 80 12 { base with fit = true };
  show "fit-tight" 80 8 { base with fit = true };
  show "fit-big" 80 40 { base with fit = true };
  show "large" 200 50 { base with size = Tui_dialog.Large };
  show "xlarge" 200 50 { base with size = Tui_dialog.Xlarge };
  show "empty" 80 24
    (Tui_dialog.create ~kind:Tui_dialog.Agent ~title:"T"
       ~title_placeholder:"P" []);
  let many_items =
    List.init 30 (fun i ->
        mk ~category:(Printf.sprintf "Cat%d" (i mod 3))
          (Printf.sprintf "v%d" i) (Printf.sprintf "Item %d" i))
  in
  let many =
    Tui_dialog.create ~kind:Tui_dialog.Agent ~title:"T"
      ~title_placeholder:"P" many_items
  in
  show "many" 80 24 many;
  show "many-sel20" 80 24 { many with selected = 20; navigated = true };
  show "many-sel20-nav" 80 24
    { many with selected = 20; navigated = true; scroll_offset = 0 };
  show "many-current" 80 24
    (Tui_dialog.create ~current:"v20" ~kind:Tui_dialog.Agent ~title:"T"
       ~title_placeholder:"P" many_items);
  show "many-wheel" 80 24
    { many with selected = 20; navigated = true; scroll_offset = 5;
      scroll_reveal = false };
  show "many-sel0-off" 80 24
    { many with selected = 0; navigated = true; scroll_offset = 10 };
  let probe label w h st x y =
    let at =
      match Tui_dialog.option_at ~width:w ~height:h st ~x ~y with
      | Some (i, it) -> Printf.sprintf "%d:%s" i (esc it.value)
      | None -> "-"
    in
    let fa =
      match Tui_dialog.footer_action_at ~width:w ~height:h st ~x ~y with
      | Some i -> string_of_int i
      | None -> "-"
    in
    Printf.printf "PROBE %s %d,%d at=%s inside=%s close=%s footer=%s\n"
      label x y at
      (b01 (Tui_dialog.inside_box ~width:w ~height:h st ~x ~y))
      (b01 (Tui_dialog.close_at ~width:w ~height:h st ~x ~y))
      fa
  in
  let fst =
    {
      base with
      footer_actions = [ ("go", "ctrl+g"); ("stop", "ctrl+s") ];
      footer_secondary = 1;
    }
  in
  List.iter
    (fun (x, y) -> probe "base" 80 24 base x y)
    [ (10, 6); (10, 7); (10, 8); (10, 9); (10, 10); (0, 0); (79, 23);
      (40, 12); (15, 6); (63, 6); (64, 6); (65, 6) ];
  List.iter
    (fun (x, y) -> probe "footer" 80 24 fst x y)
    [ (12, 18); (20, 18); (60, 18); (70, 18); (12, 19); (12, 6) ];
  List.iter
    (fun (x, y) -> probe "many" 80 24 { many with selected = 20; navigated = true } x y)
    [ (10, 6); (10, 12); (10, 20) ];
  let sync label w h st =
    Printf.printf "SYNC %s %s\n" label
      (state_short (Tui_dialog.sync_scroll ~width:w ~height:h st))
  in
  sync "many" 80 24 { many with selected = 20; navigated = true };
  sync "base" 80 24 base;
  let wheel label d st =
    Printf.printf "WHEEL %s %d %s\n" label d
      (state_short (Tui_dialog.wheel_step ~width:80 ~height:24 st d))
  in
  wheel "many" 3 many;
  wheel "many-neg" (-5) { many with scroll_offset = 4 };
  wheel "many-big" 100 many;
  wheel "base" 3 base

let sec_mouse () =
  print_endline "SEC mouse";
  let base = state_a () in
  let fst =
    {
      base with
      footer_actions = [ ("go", "ctrl+g"); ("stop", "ctrl+s") ];
      footer_secondary = 1;
    }
  in
  let kinds =
    [ ("move", Tui_dialog.Mouse_move); ("down", Mouse_down);
      ("up", Mouse_up) ]
  in
  let spots =
    [ (10, 6); (10, 7); (10, 8); (10, 9); (0, 0); (40, 12); (63, 6);
      (12, 18); (60, 18); (79, 23) ]
  in
  List.iter
    (fun (slabel, st) ->
      List.iter
        (fun (klabel, kind) ->
          List.iter
            (fun (x, y) ->
              let st', action =
                Tui_dialog.mouse_step ~width:80 ~height:24 st kind ~x ~y
              in
              Printf.printf "MOUSE %s %s %d,%d %s %s\n" slabel klabel x y
                (mouse_action_canon action) (state_short st'))
            spots)
        kinds)
    [ ("base", base); ("footer", fst) ]

let sec_render () =
  print_endline "SEC render";
  let show label ?color w h st =
    let lines = Tui_dialog.render_lines ?color ~width:w ~height:h st in
    Printf.printf "RENDER %s %dx%d lines=%d\n" label w h
      (List.length lines);
    List.iteri
      (fun i line -> Printf.printf "RL %s %d %s\n" label i (esc line))
      lines;
    Printf.printf "RENDERSTR %s %s\n" label
      (esc (Tui_dialog.render ?color ~width:w ~height:h st))
  in
  let base = state_a () in
  show "base" 80 24 base;
  show "base-nocolor" ~color:false 80 24 base;
  show "base-coloroff-state" 80 24 { base with color_enabled = false };
  show "base-color-override" ~color:true 80 24
    { base with color_enabled = false };
  show "narrow" 40 10 base;
  show "tiny" 20 5 base;
  show "wide" 200 50 base;
  show "sit" 80 24 { base with search_in_title = true };
  show "sit-filter" 80 24
    { base with search_in_title = true; filter = "alp" };
  show "body-filter" 80 24 { base with filter = "alp" };
  show "desc" 80 24 { base with description = Some "a description" };
  show "norender" 80 24 { base with render_filter = false };
  show "legacy" 80 24 { base with new_designs = false };
  show "legacy-sit" 80 24
    { base with new_designs = false; search_in_title = true };
  show "footer" 80 24
    {
      base with
      footer_actions =
        [ ("connect", "ctrl+a"); ("favorite", "ctrl+f"); ("delete", "ctrl+d") ];
      footer_secondary = 1;
    };
  show "footer-legacy" 80 24
    {
      base with
      new_designs = false;
      footer_actions =
        [ ("connect", "ctrl+a"); ("favorite", "ctrl+f"); ("delete", "ctrl+d") ];
      footer_secondary = 1;
    };
  show "footer-narrow" 50 20
    {
      base with
      footer_actions =
        [ ("connect", "ctrl+a"); ("favorite", "ctrl+f"); ("delete", "ctrl+d") ];
      footer_secondary = 2;
    };
  show "buttons" 80 24 { base with buttons = [ "OK"; "Cancel" ]; selected = 1 };
  show "footer-text" 80 24 { base with footer_text = Some "hint text" };
  show "empty" 80 24
    (Tui_dialog.create ~kind:Tui_dialog.Agent ~title:"T"
       ~title_placeholder:"P" []);
  show "nomatch" 80 24 { base with filter = "zzz" };
  show "empty-error" 80 24
    {
      (Tui_dialog.create ~kind:Tui_dialog.Agent ~title:"T"
         ~title_placeholder:"P" [])
      with
      empty_error = true;
      empty_view = Some "broken";
    };
  show "hide" 80 24 { base with hide_list = true };
  show "detail-sel" 80 24 { base with selected = 2 };
  show "sel4" 80 24 { base with selected = 4 };
  show "fit-tight" 80 8 { base with fit = true };
  show "centered" 80 24 { base with centered = true };
  show "light" 80 24 { base with theme = Tui_theme.opencode_light };
  show "palette" 100 30 (Tui_dialog.command_palette ());
  show "model" 100 30 (Tui_dialog.model_dialog models_a);
  Host.reset ~now_ms:1700000000000L ~now_sec:1700000000.0 ~tz_offset:0;
  show "sessions" 120 30
    (Tui_dialog.session_dialog ~directory:"/work/alpha" ~project_id:"p1"
       sessions_a);
  show "clamp" 5000 2000 base;
  show "zero" 0 0 base

let sec_width () =
  print_endline "SEC width";
  let cases =
    [
      "hello"; "你好"; "a😀b"; "é"; "👨‍👩‍👧"; "🇺🇸"; "🇺🇸🇨🇦";
      "1️⃣"; "❤️"; "a❤️b"; "\027[31mred\027[0m"; "\027]8;;http://x\007link\027]8;;\027\\";
      "\xff\xfe"; "a\x80b"; "\xc3"; "┃▪●"; "·…"; "한글"; "a\tb";
      "🏳️‍🌈"; "👍🏽"; "\xe2\x80\x8d"; "क्‍ष"; "x\xcc\x81y";
    ]
  in
  List.iter
    (fun s ->
      Printf.printf "WIDTH %s %d %s %s %s\n" (esc s)
        (Tui_dialog.text_width s)
        (esc (Tui_dialog.truncate 3 s))
        (esc (Tui_dialog.truncate 1 s))
        (esc (Tui_dialog.truncate 0 s)))
    cases

let () =
  sec_widths ();
  sec_items ();
  sec_create ();
  sec_fuzzy ();
  sec_visible ();
  sec_commands ();
  sec_parse ();
  sec_palette ();
  sec_model ();
  sec_dates ();
  sec_sessions ();
  sec_keys ();
  sec_bound ();
  sec_global ();
  sec_grouped ();
  sec_footer ();
  sec_layout ();
  sec_mouse ();
  sec_render ();
  sec_width ()
