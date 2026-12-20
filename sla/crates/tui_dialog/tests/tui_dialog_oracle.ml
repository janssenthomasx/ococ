(* Differential oracle for the tui_dialog crate. Drives the
   real lib/tui_dialog.ml with real lib/tui_theme.ml,
   lib/tui_util.ml, lib/fuzzy.ml, lib/fuzzy_accents.ml,
   lib/tui_keybind.ml and lib/json.ml; Tui and Message are
   stub faces (tui_stub.ml verbatim text_width/truncate,
   message_stub.ml scripted now_ms). Run under TZ=UTC0: the
   SLA side injects tz_offset_min = 0 for Unix.localtime and
   now_bits for Unix.gettimeofday. *)
open Tui_dialog

let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if c = '"' then Buffer.add_string buf "\\\""
      else if c = '\\' then Buffer.add_string buf "\\\\"
      else if c = '\n' then Buffer.add_string buf "\\n"
      else if c = '\r' then Buffer.add_string buf "\\r"
      else if c = '\t' then Buffer.add_string buf "\\t"
      else if code >= 32 && code <= 126 then Buffer.add_char buf c
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" code))
    s;
  Buffer.contents buf

let out name value = Printf.printf "%s [%s]\n" name (esc value)
let out_raw name value = Printf.printf "%s %s\n" name value
let out_int name v = Printf.printf "%s %d\n" name v
let out_bool name v =
  Printf.printf "%s %s\n" name (if v then "true" else "false")

let out_opt name = function
  | Some s -> out name ("some:" ^ s)
  | None -> out name "none"

let opt_s = function None -> "~" | Some s -> s
let bool_s b = if b then "1" else "0"

let color_s (c : Tui_theme.color) =
  Printf.sprintf "%d,%d,%d,%d" c.r c.g c.b c.a

let opt_color_s = function None -> "~" | Some c -> color_s c

let dump_item name (item : item) =
  out name
    (String.concat "|"
       [
         item.value;
         item.title;
         opt_s item.description;
         opt_s item.search_description;
         opt_s item.footer;
         opt_s item.search_footer;
         opt_s item.category;
         item.search_text;
         bool_s item.current;
         bool_s item.disabled;
         bool_s item.suggested;
         bool_s item.footer_danger;
         bool_s item.footer_selected_only;
         String.concat "\x1f" item.details;
         opt_s item.detail;
         opt_s item.gutter;
         bool_s item.footer_warning;
         opt_color_s item.row_bg;
         opt_color_s item.row_fg;
       ])

let kind_s = function
  | Commands -> "commands"
  | Model -> "model"
  | Agent -> "agent"
  | Sessions -> "sessions"

let size_s = function Medium -> "medium" | Large -> "large" | Xlarge -> "xlarge"

let dump_state name (state : state) =
  out name
    (String.concat "|"
       [
         kind_s state.kind;
         state.title;
         state.title_placeholder;
         state.filter;
         string_of_int state.selected;
         opt_s state.current;
         bool_s state.flat;
         Printf.sprintf "%Lx" (Int64.bits_of_float state.filter_threshold);
         size_s state.size;
         String.concat ";"
           (List.map (fun (t, k) -> t ^ "=" ^ k) state.footer_actions);
         string_of_int state.footer_secondary;
         bool_s state.navigated;
         string_of_int state.scroll_offset;
         bool_s state.scroll_reveal;
         opt_s state.description;
         bool_s state.search_in_title;
         bool_s state.render_filter;
         opt_s state.empty_view;
         opt_s state.no_match_view;
         bool_s state.empty_error;
         bool_s state.skip_filter;
         String.concat ";" state.buttons;
         opt_s state.footer_text;
         bool_s state.hide_list;
         bool_s state.centered;
         bool_s state.fit;
         bool_s state.new_designs;
         bool_s state.color_enabled;
       ]);
  out_int (name ^ ".options") (List.length state.options);
  List.iteri
    (fun i item -> dump_item (Printf.sprintf "%s.opt[%d]" name i) item)
    state.options;
  out (name ^ ".visible")
    (String.concat "," (List.map (fun (i : item) -> i.value) (visible_options state)));
  out_opt (name ^ ".selected_option")
    (Option.map (fun (i : item) -> i.value) (selected_option state))

let dump_values name items =
  out name (String.concat "," (List.map (fun (i : item) -> i.value) items))

let dump_command name (c : command) =
  out name
    (String.concat "|"
       [
         c.id;
         c.title;
         c.group;
         opt_s c.description;
         c.shortcut;
         bool_s c.suggested;
         bool_s c.palette;
         bool_s c.enabled;
         bool_s c.bind_disabled;
         c.layer_mode;
         string_of_int c.layer_priority;
         bool_s c.layer_enabled;
         bool_s c.layer_target_active;
         bool_s c.key_only;
       ])

let dump_session_entry name (s : session_entry) =
  out name
    (String.concat "|"
       [
         s.id;
         s.title;
         s.directory;
         s.project_id;
         opt_s s.subpath;
         opt_s s.parent_id;
         bool_s s.archived;
         Int64.to_string s.created_ms;
         Int64.to_string s.updated_ms;
         opt_s s.footer;
         opt_s s.gutter;
       ])

let action_s = function
  | Continue -> "continue"
  | Close -> "close"
  | Select v -> "select:" ^ v

let dump_step name (state, action) =
  out name
    (Printf.sprintf "filter=%s selected=%d navigated=%s scroll=%d reveal=%s action=%s"
       (esc state.filter) state.selected (bool_s state.navigated)
       state.scroll_offset (bool_s state.scroll_reveal) (action_s action))

let dump_layout name (lay : layout) =
  out name
    (Printf.sprintf
       "x=%d y=%d w=%d hy=%d hh=%d ly=%d lh=%d scroll=%d dy=%s dh=%d fy=%s bh=%d tight=%s"
       lay.box_x lay.box_y lay.box_width lay.header_y lay.header_height
       lay.list_y lay.list_height lay.scroll_offset
       (match lay.detail_y with None -> "~" | Some v -> string_of_int v)
       lay.detail_height
       (match lay.footer_y with None -> "~" | Some v -> string_of_int v)
       lay.box_height (bool_s lay.tight))

let dump_lines name lines =
  out_int (name ^ ".count") (List.length lines);
  List.iteri (fun i line -> out (Printf.sprintf "%s[%d]" name i) line) lines

let item v t = make_item ~value:v ~title:t ()

let cat_item v t c = make_item ~value:v ~title:t ~category:c ()

let section_constants () =
  out_int "dialog_width.medium" (dialog_width Medium);
  out_int "dialog_width.large" (dialog_width Large);
  out_int "dialog_width.xlarge" (dialog_width Xlarge);
  out_int "dialog_inset" dialog_inset;
  out_int "dialog_list_inset" dialog_list_inset;
  out_int "default_commands.count" (List.length default_commands);
  List.iteri
    (fun i c -> dump_command (Printf.sprintf "default_commands[%d]" i) c)
    default_commands;
  out "session_only_commands" (String.concat "," session_only_commands);
  out "leader_commands"
    (String.concat "," (List.map (fun (k, c) -> k ^ "=" ^ c) leader_commands));
  dump_command "make_command.min"
    (make_command ~id:"x.y" ~title:"X Y" ~group:"G" ());
  dump_command "make_command.full"
    (make_command ~description:"desc" ~shortcut:"ctrl+z" ~suggested:true
       ~palette:false ~enabled:false ~bind_disabled:true ~layer_mode:"plugin"
       ~layer_priority:3 ~layer_enabled:false ~layer_target_active:false
       ~key_only:true ~id:"p.q" ~title:"P Q" ~group:"Plugin" ());
  dump_session_entry "make_session_entry.min"
    (make_session_entry ~id:"ses_1" ~title:"One" ());
  dump_session_entry "make_session_entry.full"
    (make_session_entry ~directory:"/tmp/proj" ~project_id:"prj_1"
       ~subpath:"sub" ~parent_id:"ses_0" ~archived:true ~created_ms:111L
       ~updated_ms:222L ~footer:"foot" ~gutter:"7" ~id:"ses_2" ~title:"Two"
       ());
  dump_item "make_item.min" (item "v" "T");
  dump_item "make_item.full"
    (make_item ~description:"d" ~search_description:"sd" ~footer:"f"
       ~search_footer:"sf" ~category:"Cat" ~search_text:"st" ~current:true
       ~disabled:true ~suggested:true ~footer_danger:true
       ~footer_selected_only:true ~details:[ "l1"; "l2" ] ~detail:"det"
       ~gutter:"✓" ~footer_warning:true
       ~row_bg:(Tui_theme.rgb 1 2 3) ~row_fg:(Tui_theme.rgb 4 5 6)
       ~value:"v2" ~title:"T2" ());
  let theme = Tui_theme.default in
  out "theme.default"
    (String.concat "|"
       [
         color_s theme.text_base;
         color_s theme.text_muted;
         color_s theme.dialog_background_base;
         color_s theme.dialog_background_raised_high;
         color_s theme.background_action_primary.focused;
         color_s theme.text_action_primary.focused;
         color_s theme.text_action_secondary.focused;
         color_s theme.text_formfield.focused;
         color_s theme.text_formfield.selected;
         color_s theme.text_feedback_error.base;
         color_s theme.text_feedback_warning.base;
         color_s theme.background_action_destructive.base;
         color_s theme.text_action_destructive.base;
       ]);
  let theme = Tui_theme.opencode_light in
  out "theme.light"
    (String.concat "|"
       [
         color_s theme.text_base;
         color_s theme.text_muted;
         color_s theme.dialog_background_base;
         color_s theme.dialog_background_raised_high;
         color_s theme.background_action_primary.focused;
         color_s theme.text_action_primary.focused;
         color_s theme.text_action_secondary.focused;
         color_s theme.text_formfield.focused;
         color_s theme.text_formfield.selected;
         color_s theme.text_feedback_error.base;
         color_s theme.text_feedback_warning.base;
         color_s theme.background_action_destructive.base;
         color_s theme.text_action_destructive.base;
       ])

let section_create () =
  let options =
    [
      cat_item "a" "Alpha" "Fruit";
      cat_item "b" "Beta" "Veg";
      cat_item "c" "Cherry" "Fruit";
      make_item ~value:"d" ~title:"Date" ~category:"Fruit" ~disabled:true ();
      item "e" "Egg";
    ]
  in
  dump_values "group_order" (group_order options);
  dump_state "create.default"
    (create ~kind:Agent ~title:"T" ~title_placeholder:"P" options);
  dump_state "create.current"
    (create ~current:"c" ~kind:Agent ~title:"T" ~title_placeholder:"P" options);
  dump_state "create.current_missing"
    (create ~current:"zz" ~kind:Agent ~title:"T" ~title_placeholder:"P" options);
  dump_state "create.current_disabled"
    (create ~current:"d" ~kind:Agent ~title:"T" ~title_placeholder:"P" options);
  dump_state "create.full"
    (create ~flat:true ~filter_threshold:0.5 ~current:"b" ~size:Xlarge
       ~footer_actions:[ ("one", "ctrl+a"); ("two", "") ] ~footer_secondary:1
       ~description:"desc line" ~search_in_title:true ~render_filter:false
       ~empty_view:"empty!" ~no_match_view:"nomatch!" ~empty_error:true
       ~skip_filter:true ~buttons:[ "OK"; "Cancel" ] ~footer_text:"foot"
       ~hide_list:true ~centered:true ~fit:true ~new_designs:false
       ~theme:Tui_theme.opencode_light ~color_enabled:false ~kind:Sessions
       ~title:"Sessions" ~title_placeholder:"Search" options);
  let empty = create ~kind:Model ~title:"M" ~title_placeholder:"S" [] in
  out "empty_message.empty" (empty_message empty);
  out "empty_message.filter" (empty_message { empty with filter = "x" });
  let custom =
    create ~empty_view:"E" ~no_match_view:"N" ~kind:Model ~title:"M"
      ~title_placeholder:"S" []
  in
  out "empty_message.custom_empty" (empty_message custom);
  out "empty_message.custom_filter"
    (empty_message { custom with filter = "x" });
  out_bool "is_setting_option.yes"
    (is_setting_option (item "setting:theme" "Theme"));
  out_bool "is_setting_option.short" (is_setting_option (item "setting:" "S"));
  out_bool "is_setting_option.no" (is_setting_option (item "model.list" "M"))

let section_fuzzy () =
  let score name needle haystack =
    match fuzzy_score needle haystack with
    | None -> out name "none"
    | Some v -> out name (Printf.sprintf "some:%Lx" (Int64.bits_of_float v))
  in
  score "fuzzy.exact" "model" "model";
  score "fuzzy.prefix" "mod" "model list";
  score "fuzzy.subseq" "mdl" "model";
  score "fuzzy.nomatch" "xyz" "model";
  score "fuzzy.empty_needle" "" "model";
  score "fuzzy.empty_haystack" "mod" "";
  score "fuzzy.spaces" "open set" "Open settings";
  score "fuzzy.spaces_partial" "open xyz" "Open settings";
  score "fuzzy.accent" "cafe" "Café menu";
  score "fuzzy.case" "MODEL" "model";
  score "fuzzy.camel" "fb" "FooBar";
  let items =
    [
      make_item ~value:"1" ~title:"Switch model" ~category:"Agent"
        ~search_text:"model.list" ();
      make_item ~value:"2" ~title:"Switch session" ~category:"Session"
        ~search_text:"session.list" ();
      make_item ~value:"3" ~title:"Open settings" ~category:"System"
        ~search_text:"opencode.settings" ();
      make_item ~value:"4" ~title:"Model variant" ~search_text:"variant" ();
    ]
  in
  dump_values "visible_scored.model" (visible_scored "model" 0.0 items);
  dump_values "visible_scored.switch" (visible_scored "switch" 0.0 items);
  dump_values "visible_scored.threshold" (visible_scored "model" 0.99 items);
  dump_values "visible_scored.spaces" (visible_scored "open set" 0.0 items);
  dump_values "visible_scored.empty" (visible_scored "" 0.0 items)

let section_visible () =
  let commands =
    create ~kind:Commands ~title:"Commands" ~title_placeholder:"Search"
      [
        make_item ~value:"model.list" ~title:"Switch model" ~category:"Agent"
          ~suggested:true ();
        make_item ~value:"session.list" ~title:"Switch session"
          ~category:"Session" ~suggested:true ();
        make_item ~value:"setting:theme" ~title:"Theme" ~category:"Settings" ();
        make_item ~value:"session:ses_9" ~title:"Old session"
          ~category:"Session" ();
        make_item ~value:"app.exit" ~title:"Exit" ~category:"Help" ();
        make_item ~value:"off" ~title:"Off" ~category:"Help" ~disabled:true ();
      ]
  in
  dump_values "visible.commands" (visible_options commands);
  dump_values "visible.commands_filter"
    (visible_options { commands with filter = "theme" });
  let flat =
    { commands with flat = true; filter = "switch"; filter_threshold = 0.7 }
  in
  dump_values "visible.flat_filter" (visible_options flat);
  dump_values "visible.skip_filter"
    (visible_options { commands with skip_filter = true; filter = "zzz" });
  dump_values "visible.no_render_filter"
    (visible_options { commands with render_filter = false; filter = "zzz" });
  let models =
    create ~kind:Model ~title:"Select model" ~title_placeholder:"Search"
      [
        make_item ~value:"p/alpha" ~title:"Alpha" ~category:"Prov"
          ~search_description:"Prov" ();
        make_item ~value:"p/alpine" ~title:"Alpine" ~category:"Prov"
          ~search_description:"Prov" ~footer:"*" ();
        make_item ~value:"q/beta" ~title:"Beta" ~category:"Other"
          ~search_description:"Other" ();
      ]
  in
  dump_values "visible.model_filter"
    (visible_options { models with filter = "alp" });
  dump_values "visible.model_filter_provider"
    (visible_options { models with filter = "other" });
  let free =
    create ~kind:Model ~title:"Free models" ~title_placeholder:"Search"
      [
        make_item ~value:"p/alpha" ~title:"Alpha" ~search_description:"Prov" ();
        make_item ~value:"q/beta" ~title:"Beta" ~search_description:"Other" ();
      ]
  in
  dump_values "visible.free_filter_title"
    (visible_options { free with filter = "alp" });
  dump_values "visible.free_filter_provider"
    (visible_options { free with filter = "other" });
  let clamped = { models with selected = 99 } in
  out_opt "selected_option.clamp_high"
    (Option.map (fun (i : item) -> i.value) (selected_option clamped));
  out_opt "selected_option.clamp_low"
    (Option.map (fun (i : item) -> i.value)
       (selected_option { models with selected = -3 }));
  out_opt "selected_option.empty"
    (Option.map (fun (i : item) -> i.value)
       (selected_option (create ~kind:Agent ~title:"A" ~title_placeholder:"S" [])))

let section_palette () =
  out_opt "parse_session_id.mention"
    (parse_session_id "@session:ses_abcdefghijklmnopqrstuvwxyz");
  out_opt "parse_session_id.mention_short" (parse_session_id "@session:ses_abc");
  out_opt "parse_session_id.mention_bad"
    (parse_session_id "@session:ses_abcdefghijklmnopqrstuvwxy!");
  out_opt "parse_session_id.raw" (parse_session_id "ses_12345678901234567");
  out_opt "parse_session_id.raw_short" (parse_session_id "ses_1234567890123456");
  out_opt "parse_session_id.raw_space"
    (parse_session_id "ses_1234567890 1234567");
  out_opt "parse_session_id.trim" (parse_session_id "  ses_12345678901234567  ");
  out_opt "parse_session_id.none" (parse_session_id "hello");
  let sessions =
    [
      make_session_entry ~directory:"/home/u/proj" ~project_id:"prj_1"
        ~id:"ses_local1" ~title:"Local one" ();
      make_session_entry ~directory:"/home/u/other" ~project_id:"prj_2"
        ~archived:true ~id:"ses_archived1" ~title:"Archived one" ();
    ]
  in
  out_opt "palette_session_id.local" (palette_session_id ~sessions "ses_local1");
  out_opt "palette_session_id.miss" (palette_session_id ~sessions "ses_nope");
  out_opt "palette_session_id.empty" (palette_session_id ~sessions "  ");
  dump_state "palette.default" (command_palette ());
  dump_state "palette.home"
    (command_palette ~home:true ~has_sessions:true ~connected:true
       ~has_variants:true ());
  dump_state "palette.filter_model" (command_palette ~filter:"model" ());
  let settings =
    [
      {
        setting_id = "theme";
        setting_title = "Theme";
        setting_category = "Appearance";
        setting_keywords = [ "color"; "dark" ];
      };
      {
        setting_id = "keybinds.leader";
        setting_title = "Leader key";
        setting_category = "Keybinds";
        setting_keywords = [];
      };
    ]
  in
  dump_state "palette.settings"
    (command_palette ~settings ~filter:"theme" ());
  dump_state "palette.session_local"
    (command_palette ~sessions ~filter:"ses_local1" ());
  dump_state "palette.session_archived_project"
    (command_palette ~sessions
       ~projects:[ ("prj_2", Some "Other Project", Some "/elsewhere") ]
       ~filter:"ses_archived1" ());
  dump_state "palette.session_remote_searching"
    (command_palette ~sessions ~filter:"ses_12345678901234567"
       ~searching:true ());
  dump_state "palette.session_remote"
    (command_palette ~sessions ~filter:"ses_12345678901234567"
       ~remote_session:
         (make_session_entry ~directory:"/srv/remote-dir" ~project_id:"prj_9"
            ~id:"ses_12345678901234567" ~title:"Remote session" ())
       ~projects:[ ("prj_9", Some "remote-dir", Some "/srv/remote-dir") ]
       ());
  dump_state "palette.custom_commands"
    (command_palette
       ~commands:
         [
           make_command ~id:"command.palette.show" ~title:"Palette"
             ~group:"System" ();
           make_command ~id:"variant.list" ~title:"Variant" ~group:"Agent" ();
           make_command ~description:"does things" ~shortcut:"ctrl+z"
             ~suggested:true ~id:"custom.do" ~title:"Do custom" ~group:"Custom"
             ();
         ]
       ())

let model provider_id provider_name model_id name favorite free =
  {
    provider_id;
    provider_name;
    model_id;
    name;
    favorite;
    free;
    detail_text = None;
    recent_rank = None;
    favorite_rank = None;
  }

let section_model () =
  let models =
    [
      model "opencode" "OpenCode" "big-pickle" "Big Pickle" false true;
      model "opencode" "OpenCode" "free-a" "Free A" true true;
      {
        (model "opencode" "OpenCode" "deepseek-v4.1-flash-free" "DeepSeek Free"
           false true)
        with
        recent_rank = Some 0;
        detail_text = Some "128k context";
      };
      model "anthropic" "Anthropic" "claude-x" "Claude X" false false;
    ]
  in
  dump_state "model.free" (model_dialog ~connected:false models);
  dump_state "model.free_current_fav"
    (model_dialog ~connected:false ~current:"opencode/free-a" models);
  let connected_models =
    [
      {
        (model "anthropic" "Anthropic" "claude-x" "Claude X" true false) with
        favorite_rank = Some 1;
      };
      {
        (model "openai" "OpenAI" "gpt-y" "GPT Y" true false) with
        favorite_rank = Some 0;
      };
      {
        (model "anthropic" "Anthropic" "claude-z" "Claude Z" false false) with
        recent_rank = Some 0;
      };
      model "opencode" "OpenCode" "oc-1" "OC One" false false;
      model "opencode" "OpenCode" "oc-free" "OC Free" false true;
      model "opencode-go" "OpenCode Go" "go-1" "Go One" false false;
      model "zeta" "Zeta" "z-1" "Z One" false true;
      model "zeta" "Zeta" "z-2" "Z Two" false false;
    ]
  in
  dump_state "model.connected" (model_dialog connected_models);
  dump_state "model.connected_current"
    (model_dialog ~current:"openai/gpt-y" connected_models);
  dump_state "model.discovering" (model_dialog ~discovering:true []);
  dump_state "model.integration"
    (model_dialog ~integration_id:"anthropic" ~integration_name:"Anthropic"
       connected_models);
  dump_state "model.integration_unnamed"
    (model_dialog ~integration_id:"anthropic" ~integration_name:""
       connected_models);
  dump_state "model.not_connected_integration"
    (model_dialog ~connected:false ~integration_id:"anthropic"
       connected_models);
  dump_state "agent.default"
    (agent_dialog
       [ ("build", Some "Build agent"); ("plan", None); ("explore", Some "Read only") ]);
  dump_state "agent.current"
    (agent_dialog ~current:"plan" [ ("build", None); ("plan", None) ])

let now_ms = 1767225600000L (* 2026-01-01T00:00:00Z *)

let section_dates () =
  out "date.today" (session_date_category ~now_ms now_ms);
  out "date.yesterday"
    (session_date_category ~now_ms (Int64.sub now_ms 86400000L));
  out "date.old" (session_date_category ~now_ms 0L);
  out "date.2025" (session_date_category ~now_ms 1735689600000L);
  out "locale.midnight" (locale_datetime (Int64.to_float now_ms));
  out "locale.afternoon" (locale_datetime (Int64.to_float now_ms +. 13.5 *. 3600000.));
  out "locale.epoch" (locale_datetime 0.);
  out "locale.before_epoch" (locale_datetime (-3600000.));
  out_bool "session_contains.yes" (session_contains "Hello World" "o w");
  out_bool "session_contains.case" (session_contains "Hello" "ELL");
  out_bool "session_contains.no" (session_contains "Hello" "z");
  out_bool "session_contains.empty" (session_contains "Hello" "");
  let s = make_session_entry ~id:"ses_abc" ~title:"My Session" () in
  out_bool "session_matches.title" (session_matches "session" s);
  out_bool "session_matches.id" (session_matches "SES_A" s);
  out_bool "session_matches.empty" (session_matches "  " s);
  out_bool "session_matches.no" (session_matches "zzz" s);
  out_opt "session_exact_id.raw" (session_exact_id "ses_12345678901234567")

let session id title directory project_id updated =
  make_session_entry ~directory ~project_id ~updated_ms:updated ~id ~title ()

let section_sessions () =
  let sessions =
    [
      session "ses_a" "Alpha" "/proj" "prj_1" (Int64.sub now_ms 3600000L);
      session "ses_b" "Beta" "/proj" "prj_1" (Int64.sub now_ms 7200000L);
      session "ses_c" "Gamma" "/other" "prj_2" (Int64.sub now_ms 86400000L);
      {
        (session "ses_child" "Child" "/proj" "prj_1" now_ms) with
        parent_id = Some "ses_a";
      };
      {
        (session "ses_arch" "Archived" "/proj" "prj_1" now_ms) with
        archived = true;
      };
      session "ses_d" "Delta" "/elsewhere" "prj_1" (Int64.sub now_ms 1000L);
    ]
  in
  let dump_opts name options =
    out_int (name ^ ".count") (List.length options);
    List.iteri
      (fun i item -> dump_item (Printf.sprintf "%s[%d]" name i) item)
      options
  in
  dump_opts "session_options.scoped"
    (session_options ~now_ms ~directory:"/proj" ~project_id:"prj_1"
       ~filter:"" sessions);
  dump_opts "session_options.all_projects"
    (session_options ~now_ms ~all_projects:true ~directory:"/proj"
       ~project_id:"prj_1" ~filter:"" sessions);
  dump_opts "session_options.filter"
    (session_options ~now_ms ~directory:"/proj" ~project_id:"prj_1"
       ~filter:"alp" sessions);
  dump_opts "session_options.exact_child"
    (session_options ~now_ms ~directory:"/proj" ~project_id:"prj_1"
       ~filter:"ses_12345678901234567"
       (session "ses_12345678901234567" "Exact child" "/nowhere" "prj_x"
          now_ms
       :: sessions));
  dump_opts "session_options.pinned"
    (session_options ~now_ms ~tabs_enabled:false
       ~pinned:[ "ses_b"; "ses_missing"; "ses_a" ] ~directory:"/proj"
       ~project_id:"prj_1" ~filter:"" sessions);
  dump_opts "session_options.to_delete"
    (session_options ~theme:Tui_theme.default ~now_ms ~to_delete:"ses_a"
       ~directory:"/proj" ~project_id:"prj_1" ~filter:"" sessions);
  dump_opts "session_options.to_delete_no_theme"
    (session_options ~now_ms ~to_delete:"ses_a" ~directory:"/proj"
       ~project_id:"prj_1" ~filter:"" sessions);
  let many =
    List.init 55 (fun i ->
        session
          (Printf.sprintf "ses_%02d" i)
          (Printf.sprintf "S%02d" i) "/proj" "prj_1"
          (Int64.sub now_ms (Int64.of_int (i * 1000))))
  in
  dump_opts "session_options.capped"
    (session_options ~now_ms ~directory:"/proj" ~project_id:"prj_1"
       ~filter:"" many);
  dump_state "session_dialog.default"
    (session_dialog ~directory:"/proj" ~project_id:"prj_1" sessions);
  dump_state "session_dialog.project_name"
    (session_dialog ~directory:"/proj" ~project_id:"prj_1"
       ~project_name:"My Project" sessions);
  dump_state "session_dialog.all_projects"
    (session_dialog ~all_projects:true ~tabs_enabled:false
       ~pinned:[ "ses_b" ] ~directory:"/proj" ~project_id:"prj_1"
       ~project_name:"My Project" sessions);
  List.iter
    (fun (label, search_state, filter) ->
      dump_state ("session_dialog." ^ label)
        (session_dialog ~filter ~search_state ~directory:"/proj"
           ~project_id:"prj_1" []))
    [
      ("idle_empty", `Idle, "");
      ("idle_filter", `Idle, "abc");
      ("loading", `Loading, "");
      ("searching", `Searching, "abc");
      ("error_empty", `Error, "");
      ("error_filter", `Error, "abc");
    ];
  dump_state "session_dialog.selected"
    (session_dialog ~selected:99 ~navigated:true ~current:"ses_b"
       ~directory:"/proj" ~project_id:"prj_1" sessions)

let base_state () =
  create ~kind:Commands ~title:"Commands" ~title_placeholder:"Search"
    [
      make_item ~value:"suggested:model.list" ~title:"Switch model"
        ~category:"Suggested" ();
      cat_item "a" "Alpha" "Fruit";
      cat_item "b" "Beta" "Fruit";
      cat_item "c" "Cherry" "Veg";
    ]

let section_step () =
  let state = base_state () in
  dump_step "step.down" (step state Down);
  dump_step "step.up_wrap" (step state Up);
  dump_step "step.ctrl_n" (step state Ctrl_n);
  dump_step "step.ctrl_p" (step state Ctrl_p);
  dump_step "step.page_down" (step state Page_down);
  dump_step "step.page_up_from_2" (step { state with selected = 2 } Page_up);
  dump_step "step.home" (step { state with selected = 3 } Home);
  dump_step "step.end" (step state End);
  dump_step "step.enter_suggested" (step state Enter);
  dump_step "step.enter_second" (step { state with selected = 1 } Enter);
  dump_step "step.escape" (step state Escape);
  dump_step "step.ctrl_c_empty" (step state Ctrl_c);
  dump_step "step.ctrl_c_filter" (step { state with filter = "alp" } Ctrl_c);
  dump_step "step.char" (step state (Char "a"));
  dump_step "step.char_filter" (step { state with filter = "al" } (Char "p"));
  dump_step "step.backspace" (step { state with filter = "alp" } Backspace);
  dump_step "step.backspace_empty" (step state Backspace);
  dump_step "step.backspace_combining"
    (step { state with filter = "cafe\xcc\x81" } Backspace);
  dump_step "step.backspace_emoji"
    (step { state with filter = "a\xf0\x9f\x98\x80" } Backspace);
  dump_step "step.left" (step state Left);
  dump_step "step.right" (step state Right);
  dump_step "step.tab" (step state Tab);
  dump_step "step.ctrl_r" (step state Ctrl_r);
  dump_step "step.ctrl_d" (step state Ctrl_d);
  dump_step "step.other" (step state Other);
  let no_filter = { state with render_filter = false } in
  dump_step "step.char_no_render" (step no_filter (Char "a"));
  dump_step "step.backspace_no_render"
    (step { no_filter with filter = "alp" } Backspace);
  let empty = create ~kind:Agent ~title:"A" ~title_placeholder:"S" [] in
  dump_step "step.enter_empty" (step empty Enter);
  dump_step "step.down_empty" (step empty Down);
  dump_step "step.end_empty" (step empty End);
  out "strip_suggested.yes" (strip_suggested "suggested:model.list");
  out "strip_suggested.no" (strip_suggested "model.list");
  out "strip_suggested.exact" (strip_suggested "suggested:");
  out "drop_last_char.empty" (drop_last_char "");
  out "drop_last_char.ascii" (drop_last_char "abc");
  let moved = move state 1 in
  out_int "move.one" moved.selected;
  out_int "move.wrap" (move { state with selected = 3 } 1).selected;
  out_int "move.page_wrap" (move state 10).selected;
  out_int "move.empty" (move empty 1).selected

let section_step_bound () =
  let state = base_state () in
  let bindings =
    [
      ("dialog.select.prev", [ "ctrl+k"; "up" ]);
      ("dialog.select.next", [ "ctrl+j"; "down" ]);
      ("dialog.select.page_up", [ "pgup" ]);
      ("dialog.select.page_down", [ "pagedown" ]);
      ("dialog.select.home", [ "home" ]);
      ("dialog.select.end", [ "shift+g" ]);
      ("dialog.select.submit", [ "enter" ]);
    ]
  in
  dump_step "bound.prev" (step_bound bindings (Some "ctrl+k") state Other);
  dump_step "bound.next" (step_bound bindings (Some "ctrl+j") state Other);
  dump_step "bound.page_up_alias" (step_bound bindings (Some "pageup") state Other);
  dump_step "bound.page_down" (step_bound bindings (Some "pagedown") state Other);
  dump_step "bound.home" (step_bound bindings (Some "home") state Other);
  dump_step "bound.end_shift" (step_bound bindings (Some "G") state Other);
  dump_step "bound.submit_alias" (step_bound bindings (Some "return") state Other);
  dump_step "bound.unbound_key" (step_bound bindings (Some "ctrl+z") state Escape);
  dump_step "bound.none_key_string" (step_bound bindings None state Down);
  dump_step "bound.char_fallback" (step_bound bindings (Some "x") state (Char "x"));
  let leader_bindings = [ ("dialog.select.next", [ "<leader>n" ]) ] in
  dump_step "bound.leader_excluded"
    (step_bound leader_bindings (Some "<leader>n") state Other);
  let resolved = Tui_keybind.resolve (Json.Object []) in
  dump_step "bound.resolved_next" (step_bound resolved (Some "down") state Other);
  dump_step "bound.resolved_prev" (step_bound resolved (Some "ctrl+p") state Other);
  dump_step "bound.resolved_submit" (step_bound resolved (Some "return") state Other)

let section_global () =
  let dump_global name (leader, action) =
    let leader_s =
      match leader with
      | Idle -> "idle"
      | Leader_pending deadline ->
          Printf.sprintf "pending:%Lx" (Int64.bits_of_float deadline)
    in
    let action_s =
      match action with
      | Open_palette -> "open_palette"
      | Run_command c -> "run:" ^ c
      | Leader_armed -> "armed"
      | Noop -> "noop"
    in
    out name (leader_s ^ "|" ^ action_s)
  in
  dump_global "global.ctrl_p" (global_step Idle Ctrl_p);
  dump_global "global.other" (global_step Idle Down);
  dump_global "global.char" (global_step Idle (Char "x"));
  (* deadline depends on wall clock: normalize by re-arming from
     a pending state and checking the action only *)
  let armed_leader, armed_action = global_step Idle (Char "\024") in
  out "global.leader_armed_action"
    (match armed_action with Leader_armed -> "armed" | _ -> "other");
  out_bool "global.leader_pending"
    (match armed_leader with Leader_pending _ -> true | Idle -> false);
  dump_global "global.leader_q" (global_step (Leader_pending 0.) (Char "q"));
  dump_global "global.leader_x" (global_step (Leader_pending 0.) (Char "x"));
  dump_global "global.leader_unknown"
    (global_step (Leader_pending 0.) (Char "z"));
  dump_global "global.leader_nonchar" (global_step (Leader_pending 0.) Enter)

let section_geometry () =
  let state =
    create ~kind:Model ~title:"Select model" ~title_placeholder:"Search"
      ~search_in_title:true
      ~footer_actions:[ ("connect", "ctrl+a"); ("favorite", "ctrl+f") ]
      ~footer_secondary:1
      [
        make_item ~value:"a" ~title:"Alpha" ~category:"Prov"
          ~details:[ "detail one"; "detail two" ] ~detail:"Alpha facts" ();
        cat_item "b" "Beta" "Prov";
        cat_item "c" "Cherry" "Other";
      ]
  in
  out "grouped"
    (String.concat ";"
       (List.map
          (fun (cat, items) ->
            cat ^ ":"
            ^ String.concat "," (List.map (fun (i : item) -> i.value) items))
          (grouped state)));
  out "grouped.flat_filter"
    (String.concat ";"
       (List.map
          (fun (cat, items) ->
            cat ^ ":"
            ^ String.concat "," (List.map (fun (i : item) -> i.value) items))
          (grouped { state with flat = true; filter = "alp" })));
  out_bool "flatten.yes" (flatten { state with flat = true; filter = "x" });
  out_bool "flatten.no_filter" (flatten { state with flat = true });
  let desc_item =
    make_item ~value:"v" ~title:"T" ~description:"desc"
      ~search_description:"sdesc" ~footer:"foot" ~search_footer:"sfoot"
      ~category:"Cat" ()
  in
  out_opt "option_description.grouped" (option_description state desc_item);
  out_opt "option_description.flat"
    (option_description { state with flat = true; filter = "x" } desc_item);
  out_opt "option_description.same_as_category"
    (option_description state
       (make_item ~value:"v" ~title:"T" ~description:"Cat" ~category:"Cat" ()));
  out_opt "option_footer.grouped" (option_footer state desc_item);
  out_opt "option_footer.flat"
    (option_footer { state with flat = true; filter = "x" } desc_item);
  out_opt "option_footer.flat_category"
    (option_footer { state with flat = true; filter = "x" }
       (make_item ~value:"v" ~title:"T" ~category:"Cat" ~footer:"foot" ()));
  out_bool "footer_visible.always" (footer_visible ~active:false desc_item);
  out_bool "footer_visible.selected_only_inactive"
    (footer_visible ~active:false
       (make_item ~value:"v" ~title:"T" ~footer_selected_only:true ()));
  out_bool "footer_visible.selected_only_active"
    (footer_visible ~active:true
       (make_item ~value:"v" ~title:"T" ~footer_selected_only:true ()));
  let entries_list = entries state in
  out_int "entries.count" (List.length entries_list);
  List.iteri
    (fun i entry ->
      out
        (Printf.sprintf "entries[%d]" i)
        (match entry with
         | Category (title, first) ->
             Printf.sprintf "category:%s:%s:h=%d" title (bool_s first)
               (entry_height entry)
         | Option_row (index, item) ->
             Printf.sprintf "row:%d:%s:h=%d" index item.value
               (entry_height entry)
         | Detail_line text ->
             Printf.sprintf "detail:%s:h=%d" text (entry_height entry)))
    entries_list;
  out_int "wrap_line_count.simple" (wrap_line_count 10 "hello world foo");
  out_int "wrap_line_count.newlines" (wrap_line_count 10 "one\ntwo three four");
  out_int "wrap_line_count.zero_width" (wrap_line_count 0 "hello");
  out_int "wrap_line_count.empty" (wrap_line_count 10 "");
  out_int "wrap_line_count.long_word" (wrap_line_count 3 "abcdefghij kl");
  out_bool "search_in_title.yes" (search_in_title state);
  out_bool "search_in_title.legacy"
    (search_in_title { state with new_designs = false });
  out_bool "search_in_title.no_render"
    (search_in_title { state with render_filter = false });
  out_int "header_height.search_in_title" (header_height ~width:80 state);
  out_int "header_height.plain"
    (header_height ~width:80 { state with search_in_title = false });
  out_int "header_height.description"
    (header_height ~width:80
       {
         state with
         search_in_title = false;
         description = Some "a fairly long description that wraps around";
       });
  out_int "header_height.no_filter"
    (header_height ~width:80
       { state with search_in_title = false; render_filter = false });
  out_opt "detail_text.selected" (detail_text state);
  out_opt "detail_text.other" (detail_text { state with selected = 1 });
  out_bool "has_detail.yes" (has_detail state);
  out_bool "has_detail.legacy" (has_detail { state with new_designs = false });
  out_int "footer_item_width.key" (footer_item_width ("connect", "ctrl+a"));
  out_int "footer_item_width.no_key" (footer_item_width ("connect", ""));
  let dump_cells name cells =
    out name
      (String.concat ";"
         (List.map
            (fun (index, row, x, w) ->
              Printf.sprintf "%d,%d,%d,%d" index row x w)
            cells))
  in
  let actions =
    [ ("all projects", "ctrl+a"); ("delete", "ctrl+d"); ("rename", "ctrl+r") ]
  in
  dump_cells "footer_cells.new"
    (footer_cells ~new_designs:true ~inset:1 ~box_width:88 ~width:100
       ~secondary:1 actions);
  dump_cells "footer_cells.legacy"
    (footer_cells ~new_designs:false ~inset:1 ~box_width:88 ~width:100
       ~secondary:1 actions);
  dump_cells "footer_cells.narrow"
    (footer_cells ~new_designs:true ~inset:1 ~box_width:38 ~width:40
       ~secondary:2 actions);
  dump_cells "footer_cells.wrap"
    (footer_cells ~new_designs:true ~inset:1 ~box_width:60 ~width:80
       ~secondary:3
       [
         ("first action", "ctrl+a");
         ("second action", "ctrl+b");
         ("third action", "ctrl+c");
       ]);
  dump_cells "footer_cells.empty"
    (footer_cells ~new_designs:true ~inset:1 ~box_width:60 ~width:80
       ~secondary:0 []);
  dump_cells "footer_cells.inset0"
    (footer_cells ~new_designs:true ~inset:0 ~box_width:60 ~width:80
       ~secondary:1 actions);
  out_int "footer_rows.new"
    (footer_rows ~new_designs:true ~inset:1 ~box_width:88 ~width:100
       ~secondary:1 actions);
  out_int "footer_rows.narrow"
    (footer_rows ~new_designs:true ~inset:1 ~box_width:38 ~width:40
       ~secondary:2 actions);
  out_int "footer_rows.empty"
    (footer_rows ~new_designs:true ~inset:1 ~box_width:60 ~width:80
       ~secondary:0 [])

let many_items n =
  List.init n (fun i ->
      cat_item
        (Printf.sprintf "v%02d" i)
        (Printf.sprintf "Item %02d" i)
        (if i mod 5 = 0 then Printf.sprintf "Cat %d" (i / 5) else "Cat 0"))

let section_layout () =
  let state = base_state () in
  dump_layout "layout.base" (layout ~width:80 ~height:24 state);
  dump_layout "layout.narrow" (layout ~width:40 ~height:20 state);
  dump_layout "layout.tiny" (layout ~width:10 ~height:5 state);
  dump_layout "layout.large"
    (layout ~width:120 ~height:40 { state with size = Large });
  dump_layout "layout.xlarge"
    (layout ~width:200 ~height:50 { state with size = Xlarge });
  dump_layout "layout.centered"
    (layout ~width:80 ~height:24 { state with centered = true });
  dump_layout "layout.hide_list"
    (layout ~width:80 ~height:24 { state with hide_list = true });
  dump_layout "layout.empty"
    (layout ~width:80 ~height:24
       (create ~kind:Agent ~title:"A" ~title_placeholder:"S" []));
  dump_layout "layout.footer_actions"
    (layout ~width:80 ~height:24
       {
         state with
         footer_actions = [ ("one", "ctrl+a"); ("two", "ctrl+b") ];
         footer_secondary = 1;
       });
  dump_layout "layout.buttons"
    (layout ~width:80 ~height:24 { state with buttons = [ "OK"; "Cancel" ] });
  dump_layout "layout.footer_text"
    (layout ~width:80 ~height:24 { state with footer_text = Some "note" });
  dump_layout "layout.detail"
    (layout ~width:80 ~height:24
       (create ~kind:Model ~title:"M" ~title_placeholder:"S"
          [
            make_item ~value:"a" ~title:"Alpha"
              ~detail:"some detail text here" ();
            item "b" "Beta";
          ]));
  let fit_state =
    {
      (create ~kind:Agent ~title:"A" ~title_placeholder:"S" (many_items 30))
      with
      fit = true;
      footer_actions = [ ("one", "ctrl+a") ];
    }
  in
  dump_layout "layout.fit_tight" (layout ~width:80 ~height:20 fit_state);
  dump_layout "layout.fit_loose" (layout ~width:80 ~height:60 fit_state);
  let scroll_state =
    create ~current:"v20" ~kind:Agent ~title:"A" ~title_placeholder:"S"
      (many_items 30)
  in
  dump_layout "layout.scroll_centered" (layout ~width:80 ~height:24 scroll_state);
  dump_layout "layout.scroll_navigated"
    (layout ~width:80 ~height:24
       { scroll_state with navigated = true; scroll_offset = 0 });
  dump_layout "layout.scroll_reveal_down"
    (layout ~width:80 ~height:24
       {
         scroll_state with
         navigated = true;
         selected = 25;
         scroll_offset = 0;
       });
  dump_layout "layout.scroll_no_reveal"
    (layout ~width:80 ~height:24
       {
         scroll_state with
         navigated = true;
         selected = 25;
         scroll_offset = 3;
         scroll_reveal = false;
       });
  let synced = sync_scroll ~width:80 ~height:24 scroll_state in
  out_int "sync_scroll.offset" synced.scroll_offset;
  let wheeled = wheel_step ~width:80 ~height:24 scroll_state 3 in
  out "wheel_step.down"
    (Printf.sprintf "%d:%s" wheeled.scroll_offset (bool_s wheeled.scroll_reveal));
  let wheeled_up = wheel_step ~width:80 ~height:24 wheeled (-100) in
  out_int "wheel_step.clamp_up" wheeled_up.scroll_offset;
  let wheeled_far = wheel_step ~width:80 ~height:24 scroll_state 1000 in
  out_int "wheel_step.clamp_down" wheeled_far.scroll_offset

let section_mouse () =
  let state =
    {
      (base_state ()) with
      footer_actions = [ ("one", "ctrl+a"); ("two", "ctrl+b") ];
      footer_secondary = 1;
    }
  in
  let lay = layout ~width:80 ~height:24 state in
  let dump_option_at name x y =
    match option_at ~width:80 ~height:24 state ~x ~y with
    | None -> out name "none"
    | Some (index, item) -> out name (Printf.sprintf "%d:%s" index item.value)
  in
  dump_option_at "option_at.first_row" (lay.box_x + 5) lay.list_y;
  dump_option_at "option_at.second_row" (lay.box_x + 5) (lay.list_y + 1);
  dump_option_at "option_at.header" (lay.box_x + 5) (lay.list_y - 1);
  dump_option_at "option_at.outside_x" 0 lay.list_y;
  dump_option_at "option_at.below" (lay.box_x + 5)
    (lay.list_y + lay.list_height);
  out_bool "inside_box.center"
    (inside_box ~width:80 ~height:24 state ~x:(lay.box_x + 5)
       ~y:(lay.box_y + 1));
  out_bool "inside_box.outside"
    (inside_box ~width:80 ~height:24 state ~x:0 ~y:0);
  out_bool "close_at.esc"
    (close_at ~width:80 ~height:24 state
       ~x:(lay.box_x + lay.box_width - dialog_list_inset - 2) ~y:lay.header_y);
  out_bool "close_at.elsewhere"
    (close_at ~width:80 ~height:24 state ~x:lay.box_x ~y:lay.header_y);
  let footer_y = Option.value lay.footer_y ~default:0 in
  let cells =
    footer_cells ~new_designs:true ~inset:1 ~box_width:lay.box_width ~width:80
      ~secondary:1 state.footer_actions
  in
  List.iteri
    (fun i (index, row, cx, w) ->
      out
        (Printf.sprintf "footer_action_at.cell%d" i)
        (match
           footer_action_at ~width:80 ~height:24 state ~x:(lay.box_x + cx + 1)
             ~y:(footer_y + row)
         with
         | None -> "none"
         | Some v -> string_of_int v);
      ignore (index, w))
    cells;
  out "footer_action_at.above"
    (match footer_action_at ~width:80 ~height:24 state ~x:lay.box_x ~y:0 with
     | None -> "none"
     | Some v -> string_of_int v);
  let dump_mouse name (next, action) =
    out name
      (Printf.sprintf "selected=%d scroll=%d reveal=%s action=%s" next.selected
         next.scroll_offset (bool_s next.scroll_reveal)
         (match action with
          | Mouse_continue -> "continue"
          | Mouse_close -> "close"
          | Mouse_select v -> "select:" ^ v
          | Mouse_footer i -> "footer:" ^ string_of_int i))
  in
  dump_mouse "mouse.move_row"
    (mouse_step ~width:80 ~height:24 state Mouse_move ~x:(lay.box_x + 5)
       ~y:(lay.list_y + 2));
  dump_mouse "mouse.down_row"
    (mouse_step ~width:80 ~height:24 state Mouse_down ~x:(lay.box_x + 5)
       ~y:(lay.list_y + 1));
  dump_mouse "mouse.move_outside"
    (mouse_step ~width:80 ~height:24 state Mouse_move ~x:0 ~y:0);
  dump_mouse "mouse.up_row"
    (mouse_step ~width:80 ~height:24 state Mouse_up ~x:(lay.box_x + 5)
       ~y:lay.list_y);
  dump_mouse "mouse.up_close"
    (mouse_step ~width:80 ~height:24 state Mouse_up
       ~x:(lay.box_x + lay.box_width - dialog_list_inset - 2) ~y:lay.header_y);
  let _, _, cx0, _ = List.nth cells 0 in
  dump_mouse "mouse.up_footer"
    (mouse_step ~width:80 ~height:24 state Mouse_up ~x:(lay.box_x + cx0 + 1)
       ~y:footer_y);
  dump_mouse "mouse.up_inside"
    (mouse_step ~width:80 ~height:24 state Mouse_up ~x:(lay.box_x + 5)
       ~y:(lay.box_y + 1));
  dump_mouse "mouse.up_outside"
    (mouse_step ~width:80 ~height:24 state Mouse_up ~x:0 ~y:0)

let section_render () =
  let palette = command_palette ~home:true ~has_sessions:true () in
  dump_lines "render.palette_plain"
    (render_lines ~color:false ~width:80 ~height:24 palette);
  dump_lines "render.palette_color"
    (render_lines ~width:80 ~height:24 palette);
  dump_lines "render.palette_filter"
    (render_lines ~color:false ~width:80 ~height:24
       (command_palette ~filter:"model" ()));
  dump_lines "render.palette_narrow"
    (render_lines ~color:false ~width:40 ~height:20 palette);
  let models =
    model_dialog ~current:"anthropic/claude-x"
      [
        model "anthropic" "Anthropic" "claude-x" "Claude X" true false;
        model "openai" "OpenAI" "gpt-y" "GPT Y" false false;
        model "opencode" "OpenCode" "oc-free" "OC Free" false true;
      ]
  in
  dump_lines "render.model_plain"
    (render_lines ~color:false ~width:80 ~height:24 models);
  dump_lines "render.model_color" (render_lines ~width:80 ~height:24 models);
  dump_lines "render.model_light"
    (render_lines ~width:80 ~height:24
       (model_dialog ~theme:Tui_theme.opencode_light
          [ model "anthropic" "Anthropic" "claude-x" "Claude X" true false ]));
  let sessions_dialog =
    session_dialog ~directory:"/proj" ~project_id:"prj_1"
      ~project_name:"My Project"
      [
        session "ses_a" "Alpha session" "/proj" "prj_1"
          (Int64.sub now_ms 3600000L);
        session "ses_b" "Beta session" "/proj" "prj_1"
          (Int64.sub now_ms 90000000L);
      ]
  in
  dump_lines "render.sessions_plain"
    (render_lines ~color:false ~width:100 ~height:24 sessions_dialog);
  let agent =
    agent_dialog ~current:"plan"
      [ ("build", Some "Build agent"); ("plan", Some "Plan agent") ]
  in
  dump_lines "render.agent_plain"
    (render_lines ~color:false ~width:80 ~height:24 agent);
  dump_lines "render.agent_legacy"
    (render_lines ~color:false ~width:80 ~height:24
       { agent with new_designs = false });
  dump_lines "render.agent_legacy_color"
    (render_lines ~width:80 ~height:24 { agent with new_designs = false });
  let alert =
    create ~hide_list:true ~buttons:[ "OK"; "Cancel" ]
      ~kind:Agent ~title:"Delete session?" ~title_placeholder:""
      ~render_filter:false ~centered:true []
  in
  dump_lines "render.alert_buttons"
    (render_lines ~color:false ~width:80 ~height:24 alert);
  dump_lines "render.alert_buttons_color"
    (render_lines ~width:80 ~height:24 { alert with selected = 1 });
  let footer_text_state =
    create ~footer_text:"Press esc to close" ~kind:Agent ~title:"Info"
      ~title_placeholder:"Search" [ item "a" "Alpha" ]
  in
  dump_lines "render.footer_text"
    (render_lines ~color:false ~width:80 ~height:24 footer_text_state);
  let empty =
    create ~kind:Model ~title:"Select model" ~title_placeholder:"Search" []
  in
  dump_lines "render.empty" (render_lines ~color:false ~width:80 ~height:24 empty);
  dump_lines "render.no_match"
    (render_lines ~color:false ~width:80 ~height:24
       { empty with filter = "zzz" });
  dump_lines "render.empty_error_color"
    (render_lines ~width:80 ~height:24
       { empty with empty_view = Some "Could not load."; empty_error = true });
  let described =
    create ~description:"Choose one of the options below to continue"
      ~kind:Agent ~title:"Pick" ~title_placeholder:"Filter options"
      [ cat_item "a" "Alpha" "Fruit"; cat_item "b" "Beta" "Fruit" ]
  in
  dump_lines "render.description"
    (render_lines ~color:false ~width:80 ~height:24 described);
  dump_lines "render.description_legacy"
    (render_lines ~color:false ~width:80 ~height:24
       { described with new_designs = false });
  let rows =
    create ~kind:Model ~title:"Select model" ~title_placeholder:"Search"
      ~search_in_title:true ~current:"b"
      [
        make_item ~value:"a" ~title:"Alpha" ~category:"Prov"
          ~description:"first" ~footer:"ctrl+a" ~details:[ "muted detail" ]
          ~detail:"Alpha facts" ();
        make_item ~value:"b" ~title:"Beta" ~category:"Prov" ~current:true
          ~footer:"99%" ~footer_danger:true ();
        make_item ~value:"c" ~title:"Gamma" ~category:"Other"
          ~footer:"only selected" ~footer_selected_only:true ();
      ]
  in
  dump_lines "render.rows_plain"
    (render_lines ~color:false ~width:80 ~height:24 rows);
  dump_lines "render.rows_color" (render_lines ~width:80 ~height:24 rows);
  dump_lines "render.rows_selected_c"
    (render_lines ~width:80 ~height:24 { rows with selected = 2 });
  dump_lines "render.large"
    (render_lines ~color:false ~width:120 ~height:30
       { palette with size = Large });
  dump_lines "render.xlarge"
    (render_lines ~color:false ~width:160 ~height:30
       { palette with size = Xlarge });
  dump_lines "render.fit_tight"
    (render_lines ~color:false ~width:80 ~height:16
       {
         (create ~kind:Agent ~title:"A" ~title_placeholder:"S" (many_items 30))
         with
         fit = true;
         footer_actions = [ ("one", "ctrl+a") ];
       });
  out "render.joined" (render ~color:false ~width:80 ~height:10 agent);
  out_int "text_width.ascii" (text_width "hello");
  out_int "text_width.wide" (text_width "你好世界");
  out_int "text_width.emoji" (text_width "a😀b");
  out "truncate.short" (truncate 10 "hello");
  out "truncate.long" (truncate 5 "hello world");
  out "truncate.wide" (truncate 5 "你好世界啊");
  out "truncate_chars.long" (truncate_chars 5 "hello world");
  out "truncate_chars.short" (truncate_chars 20 "hello");
  out "styled.default" (styled agent "text");
  out "styled.disabled" (styled ~color:false agent "text");
  out "styled.fg_bg_bold"
    (styled agent ~fg:(Tui_theme.rgb 255 0 0) ~bg:(Tui_theme.rgb 0 0 255)
       ~bold:true "text");
  out "styled.empty" (styled agent "")

let () =
  section_constants ();
  section_create ();
  section_fuzzy ();
  section_visible ();
  section_palette ();
  section_model ();
  section_dates ();
  section_sessions ();
  section_step ();
  section_step_bound ();
  section_global ();
  section_geometry ();
  section_layout ();
  section_mouse ();
  section_render ()
