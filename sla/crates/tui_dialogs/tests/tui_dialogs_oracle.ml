(* Differential oracle for sla/crates/tui_dialogs: drives the
   real lib/tui_dialogs.ml. Dependencies: real lib/tui_theme.ml,
   lib/tui_util.ml, lib/fuzzy.ml, lib/fuzzy_accents.ml; Tui and
   Tui_dialog are verbatim-extraction stubs of the closure
   tui_dialogs reaches (tui_stub.ml, tui_dialog_stub.ml).
   Host injection mirrors: config_dialog's stored callback is
   an association list keyed by setting_id (same list the SLA
   harness passes as Vec<TdStored>); setting.format functions
   are the real registry closures. Prints one fact per line;
   the SLA harness prints the same lines. *)

module D = Tui_dialogs
module TD = Tui_dialog

let esc s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if code >= 32 && code < 127 && c <> '\\' && c <> '|' then
        Buffer.add_char buf c
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" code))
    s;
  Buffer.contents buf

let b01 b = if b then "1" else "0"
let opt_s = function None -> "-" | Some s -> esc s
let bits f = Printf.sprintf "%016Lx" (Int64.bits_of_float f)
let lst items = "[" ^ String.concat ";" items ^ "]"
let strs l = lst (List.map esc l)
let actions l = lst (List.map (fun (t, k) -> esc t ^ "," ^ esc k) l)
let out tag value = Printf.printf "%s|%s\n" tag value

let color_s (c : Tui_theme.color) =
  Printf.sprintf "%d,%d,%d,%d" c.r c.g c.b c.a

let theme_s (t : Tui_theme.t) =
  String.concat ","
    [
      color_s t.text_base;
      color_s t.text_muted;
      color_s t.dialog_background_base;
      color_s t.dialog_background_raised_high;
    ]

let item_s (it : TD.item) =
  String.concat "|"
    [
      esc it.value;
      esc it.title;
      opt_s it.description;
      opt_s it.search_description;
      opt_s it.footer;
      opt_s it.search_footer;
      opt_s it.category;
      esc it.search_text;
      b01 it.current;
      b01 it.disabled;
      b01 it.suggested;
      b01 it.footer_danger;
      b01 it.footer_selected_only;
      strs it.details;
      opt_s it.detail;
      opt_s it.gutter;
      b01 it.footer_warning;
      (match it.row_bg with None -> "-" | Some c -> color_s c);
      (match it.row_fg with None -> "-" | Some c -> color_s c);
    ]

let kind_s = function
  | TD.Commands -> "0"
  | TD.Model -> "1"
  | TD.Agent -> "2"
  | TD.Sessions -> "3"

let size_s = function TD.Medium -> "0" | TD.Large -> "1" | TD.Xlarge -> "2"

let dialog_s (d : TD.state) =
  String.concat "|"
    ([
       kind_s d.kind;
       esc d.title;
       esc d.title_placeholder;
       esc d.filter;
       string_of_int d.selected;
       opt_s d.current;
       b01 d.flat;
       bits d.filter_threshold;
       size_s d.size;
       actions d.footer_actions;
       string_of_int d.footer_secondary;
       b01 d.navigated;
       string_of_int d.scroll_offset;
       b01 d.scroll_reveal;
       opt_s d.description;
       b01 d.search_in_title;
       b01 d.render_filter;
       opt_s d.empty_view;
       opt_s d.no_match_view;
       b01 d.empty_error;
       b01 d.skip_filter;
       strs d.buttons;
       opt_s d.footer_text;
       b01 d.hide_list;
       b01 d.centered;
       b01 d.fit;
       b01 d.new_designs;
       theme_s d.theme;
       b01 d.color_enabled;
       string_of_int (List.length d.options);
     ]
    @ List.map item_s d.options
    @ [ "visible=" ^ string_of_int (List.length (TD.visible_options d)) ]
    @ List.map item_s (TD.visible_options d))

let value_s = function
  | D.SBool b -> "bool:" ^ b01 b
  | D.SString s -> "str:" ^ esc s
  | D.SNumber f -> "num:" ^ bits f

let opt_value = function None -> "-" | Some v -> value_s v

let format_kind_s (s : D.setting) =
  match s.format with
  | None -> "none"
  | Some f ->
      (* identify the three registry closures by probing *)
      let a = f (D.SNumber 1.005) in
      let b = f (D.SNumber 2000.0) in
      let c = f (D.SNumber 0.4) in
      if a = "1.00" || a = "1.01" then "2f"
      else if b = "2000 ms" then "gms"
      else if c = "40%" then "pct"
      else "other:" ^ esc a ^ "," ^ esc b ^ "," ^ esc c

let setting_s ?(format_label = None) (s : D.setting) =
  String.concat "|"
    [
      esc s.title;
      esc s.category;
      strs s.path;
      esc s.description;
      value_s s.default;
      opt_value s.rich_media_default;
      (match s.values with
       | None -> "-"
       | Some vs -> lst (List.map value_s vs));
      (match s.labels with None -> "-" | Some ls -> strs ls);
      (match s.step with None -> "-" | Some f -> bits f);
      (match s.min_value with None -> "-" | Some f -> bits f);
      (match s.max_value with None -> "-" | Some f -> bits f);
      (match format_label with Some l -> l | None -> format_kind_s s);
      strs s.keywords;
      b01 s.opens_picker;
      esc (D.setting_id s);
    ]

let server name status error integration_id : D.mcp_server =
  { name; status; error; integration_id }

let server_s (s : D.mcp_server) =
  String.concat "|" [ esc s.name; esc s.status; opt_s s.error; opt_s s.integration_id ]

let panel_s (p : D.panel) =
  String.concat "|"
    [
      esc p.title;
      esc p.close_label;
      strs p.lines;
      lst (List.map string_of_int p.muted_lines);
      actions p.footer_actions;
      string_of_int p.footer_secondary;
      size_s p.size;
      b01 p.new_designs;
      theme_s p.theme;
      b01 p.color_enabled;
    ]

let render_s ~width ~height p =
  strs (D.render_panel_lines ~width ~height p)

let keys : (string * TD.key) list =
  [
    ("char_c", TD.Char "c");
    ("char_C", TD.Char "C");
    ("char_empty", TD.Char "");
    ("char_cc", TD.Char "cc");
    ("enter", TD.Enter);
    ("escape", TD.Escape);
    ("up", TD.Up);
    ("down", TD.Down);
    ("left", TD.Left);
    ("right", TD.Right);
    ("ctrl_p", TD.Ctrl_p);
    ("ctrl_n", TD.Ctrl_n);
    ("page_up", TD.Page_up);
    ("page_down", TD.Page_down);
    ("home", TD.Home);
    ("end", TD.End);
    ("backspace", TD.Backspace);
    ("ctrl_c", TD.Ctrl_c);
    ("ctrl_r", TD.Ctrl_r);
    ("ctrl_d", TD.Ctrl_d);
    ("tab", TD.Tab);
    ("other", TD.Other);
  ]

let () =
  (* constants *)
  out "help_title" (esc D.help_title);
  out "help_close" (esc D.help_close_label);
  out "help_text1" (esc (D.help_text "ctrl+p"));
  out "help_text2" (esc (D.help_text ""));
  out "help_text3" (esc (D.help_text "⌘K"));
  out "status_title" (esc D.status_title);
  out "debug_title" (esc D.debug_title);
  out "debug_desc" (esc D.debug_description);
  out "debug_toast" (esc D.debug_copied_toast);
  out "skill_no_match" (esc D.skill_no_match);
  out "rename_title" (esc D.rename_title);
  out "rename_ph" (esc D.rename_placeholder);
  out "usage_title" (esc D.usage_title);
  out "usage_loading" (esc D.usage_loading);
  out "usage_signed_out" (esc D.usage_signed_out_text);
  out "usage_empty" (esc D.usage_empty_text);
  out "usage_no_limits1" (esc (D.usage_no_limits "gpt-x"));
  out "usage_no_limits2" (esc (D.usage_no_limits ""));
  out "theme_default" (theme_s Tui_theme.default);
  out "theme_light" (theme_s Tui_theme.opencode_light);
  out "dialog_width" (lst (List.map (fun s -> string_of_int (TD.dialog_width s)) [ TD.Medium; TD.Large; TD.Xlarge ]));
  out "dialog_inset" (string_of_int TD.dialog_inset);
  (* help_step / debug_step / debug_footer *)
  List.iter
    (fun (name, key) ->
      out ("help_step_" ^ name)
        (match D.help_step key with `Close -> "close" | `Continue -> "continue"))
    keys;
  List.iter
    (fun new_designs ->
      List.iter
        (fun copied ->
          List.iter
            (fun (name, key) ->
              out
                (Printf.sprintf "debug_step_%s_%s_%s" (b01 new_designs)
                   (b01 copied) name)
                (match D.debug_step ~new_designs copied key with
                 | `Close -> "close"
                 | `Copy b -> "copy:" ^ b01 b
                 | `Continue -> "continue"))
            keys;
          let t, k = D.debug_footer_action ~new_designs ~copied in
          out
            (Printf.sprintf "debug_footer_%s_%s" (b01 new_designs) (b01 copied))
            (esc t ^ "," ^ esc k))
        [ false; true ])
    [ false; true ];
  (* status_lines *)
  let status_cases =
    [
      [];
      [ server "a" "connected" None None ];
      [
        server "a" "connected" None None;
        server "b" "failed" (Some "boom") None;
        server "c" "failed" None None;
        server "d" "disabled" (Some "x") None;
        server "e" "needs_auth" (Some "login") (Some "int1");
        server "f" "needs_auth" None None;
        server "g" "pending" None None;
        server "h" "weird" (Some "e") None;
        server "" "" None None;
      ];
    ]
  in
  List.iteri
    (fun i servers ->
      out (Printf.sprintf "status_lines_%d" i) (strs (D.status_lines servers)))
    status_cases;
  (* debug entries *)
  let entry_cases =
    [
      D.debug_entries ~version:"1.2.3" ~channel:"stable" ~date:"2026-12-20"
        ~os:"linux" ~terminal:"xterm" ~session_id:(Some "ses_1")
        ~model:(Some "gpt-x");
      D.debug_entries ~version:"" ~channel:"" ~date:"" ~os:"" ~terminal:""
        ~session_id:None ~model:None;
      [
        { D.label = "A"; value = "1" };
        { D.label = "0123456789"; value = "2" };
        { D.label = "0123456789x"; value = "3" };
        { D.label = ""; value = "" };
        { D.label = "会话"; value = "v|\\x" };
      ];
      [];
    ]
  in
  List.iteri
    (fun i entries ->
      out (Printf.sprintf "debug_entries_%d" i)
        (lst (List.map (fun (e : D.debug_entry) -> esc e.label ^ "=" ^ esc e.value) entries));
      out (Printf.sprintf "debug_copy_%d" i) (esc (D.debug_copy_text entries));
      out (Printf.sprintf "debug_lines_%d" i) (strs (D.debug_lines entries)))
    entry_cases;
  (* variant dialog *)
  let variant_cases =
    [
      ([], None);
      ([ "default" ], None);
      ([ "low"; "high" ], None);
      ([ "default"; "low"; "default"; "high" ], Some "high");
      ([ "low"; "high" ], Some "missing");
      ([ "low"; "low" ], Some "low");
      ([ "" ], Some "");
    ]
  in
  List.iteri
    (fun i (variants, current) ->
      out (Printf.sprintf "variant_dialog_%d" i)
        (dialog_s (D.variant_dialog ?current variants)))
    variant_cases;
  out "variant_dialog_light"
    (dialog_s
       (D.variant_dialog ~theme:Tui_theme.opencode_light ~color_enabled:false
          ~current:"low" [ "low"; "high" ]));
  List.iter
    (fun v -> out ("variant_value_" ^ esc v) (opt_s (D.variant_value v)))
    [ "default"; "low"; ""; "Default" ];
  (* collapse_ws *)
  List.iteri
    (fun i text ->
      out (Printf.sprintf "collapse_%d" i) (esc (D.collapse_ws text)))
    [
      "";
      "   ";
      "a";
      "  a  b  ";
      "a\tb\nc\rd";
      "\t\n a \n\t b \r\n";
      "a  \t  b";
      "会话  测试";
      "a\x0bb\x0cc";
    ];
  (* skill dialog *)
  let skill_cases : D.skill_load list =
    [
      Loading;
      Failed "net down";
      Failed "";
      Loaded [];
      Loaded
        [
          { D.id = "s1"; skill_name = "alpha"; description = Some "does  things\nwell" };
          { D.id = "s2"; skill_name = "b"; description = None };
          { D.id = "s3"; skill_name = "gamma-long"; description = Some "   " };
          { D.id = "s4"; skill_name = ""; description = Some "" };
          { D.id = "s1"; skill_name = "alpha"; description = Some "dup" };
        ];
    ]
  in
  List.iteri
    (fun i load ->
      out (Printf.sprintf "skill_dialog_%d" i) (dialog_s (D.skill_dialog load));
      out (Printf.sprintf "skill_empty_%d" i) (strs (D.skill_empty_lines load)))
    skill_cases;
  out "skill_dialog_light"
    (dialog_s
       (D.skill_dialog ~theme:Tui_theme.opencode_light ~color_enabled:false
          (Loaded [ { D.id = "x"; skill_name = "x"; description = None } ])));
  (* mcp label/toggle/footer/select *)
  let mcp_servers =
    [
      server "zeta" "connected" None None;
      server "alpha" "failed" (Some "e1") None;
      server "alpha" "pending" None None;
      server "mid" "needs_auth" None (Some "int9");
      server "beta" "disabled" (Some "e2") None;
      server "omega" "needs_auth" (Some "e3") None;
      server "kappa" "failed" None None;
      server "iota" "connected" (Some "e4") (Some "int2");
    ]
  in
  List.iter
    (fun loading ->
      List.iter
        (fun s ->
          out
            (Printf.sprintf "mcp_label_%s_%s_%s" (b01 loading) (esc s.D.name)
               (esc s.D.status))
            (esc (D.mcp_status_label ~loading s)))
        mcp_servers)
    [ false; true ];
  List.iter
    (fun s ->
      out ("mcp_toggle_" ^ esc s.D.name ^ "_" ^ esc s.D.status)
        (esc (D.mcp_toggle_title (Some s))))
    mcp_servers;
  out "mcp_toggle_none" (esc (D.mcp_toggle_title None));
  List.iter
    (fun focused ->
      out ("mcp_footer_" ^ opt_s focused)
        (actions (D.mcp_footer_actions mcp_servers focused)))
    [ None; Some "zeta"; Some "alpha"; Some "missing"; Some "mid" ];
  out "mcp_footer_empty" (actions (D.mcp_footer_actions [] None));
  out "mcp_footer_empty_focused" (actions (D.mcp_footer_actions [] (Some "x")));
  out "mcp_dialog" (dialog_s (D.mcp_dialog mcp_servers));
  out "mcp_dialog_initial"
    (dialog_s (D.mcp_dialog ~initial:"mid" ~loading:[ "alpha"; "zeta"; "nope" ] mcp_servers));
  out "mcp_dialog_empty" (dialog_s (D.mcp_dialog []));
  out "mcp_dialog_light"
    (dialog_s
       (D.mcp_dialog ~theme:Tui_theme.opencode_light ~color_enabled:false
          ~initial:"missing" mcp_servers));
  List.iter
    (fun name ->
      out ("mcp_select_" ^ esc name)
        (match D.mcp_select mcp_servers name with
         | D.Mcp_sign_in id -> "sign_in:" ^ esc id
         | D.Mcp_detail s -> "detail:" ^ server_s s
         | D.Mcp_nothing -> "nothing"))
    [ "zeta"; "alpha"; "mid"; "beta"; "omega"; "kappa"; "iota"; "missing" ];
  (* settings registry *)
  out "settings_count" (string_of_int (List.length D.settings));
  List.iteri
    (fun i s -> out (Printf.sprintf "setting_%d" i) (setting_s s))
    D.settings;
  out "bool_values" (lst (List.map value_s D.bool_values));
  out "bool_labels" (strs D.bool_labels);
  out "strings_helper" (lst (List.map value_s (D.strings [ "a"; ""; "b" ])));
  (* setting_value / display / change over registry + customs *)
  let stored_cases : (string * D.setting_value option) list =
    [
      ("none", None);
      ("bool_t", Some (D.SBool true));
      ("bool_f", Some (D.SBool false));
      ("str_system", Some (D.SString "system"));
      ("str_dark", Some (D.SString "dark"));
      ("str_opencode", Some (D.SString "opencode"));
      ("str_other", Some (D.SString "other"));
      ("str_empty", Some (D.SString ""));
      ("num_3", Some (D.SNumber 3.0));
      ("num_2675", Some (D.SNumber 2.675));
      ("num_0125", Some (D.SNumber 0.125));
      ("num_neg", Some (D.SNumber (-1.005)));
      ("num_04", Some (D.SNumber 0.4));
      ("num_0455", Some (D.SNumber 0.455));
      ("num_2000", Some (D.SNumber 2000.0));
      ("num_2505", Some (D.SNumber 250.5));
      ("num_small", Some (D.SNumber 0.0000123));
      ("num_big", Some (D.SNumber 1234567.0));
      ("num_1e20", Some (D.SNumber 1e20));
      ("num_0", Some (D.SNumber 0.0));
      ("num_neg0", Some (D.SNumber (-0.0)));
      ("num_inf", Some (D.SNumber infinity));
      ("num_neginf", Some (D.SNumber neg_infinity));
      ("num_nan", Some (D.SNumber nan));
    ]
  in
  List.iteri
    (fun i s ->
      List.iter
        (fun (name, stored) ->
          out
            (Printf.sprintf "setting_display_%d_%s" i name)
            (esc (D.setting_display stored s));
          out
            (Printf.sprintf "setting_value_%d_%s" i name)
            (value_s (D.setting_value stored s));
          out
            (Printf.sprintf "setting_value_rich_%d_%s" i name)
            (value_s (D.setting_value ~rich_media:true stored s)))
        stored_cases;
      List.iter
        (fun direction ->
          List.iter
            (fun (name, stored) ->
              out
                (Printf.sprintf "setting_change_%d_%d_%s" i direction name)
                (opt_value (D.setting_change stored s direction)))
            [
              ("none", None);
              ("bool_t", Some (D.SBool true));
              ("str_dark", Some (D.SString "dark"));
              ("str_other", Some (D.SString "other"));
              ("num_3", Some (D.SNumber 3.0));
              ("num_04", Some (D.SNumber 0.4));
              ("num_nan", Some (D.SNumber nan));
            ])
        [ 1; -1; 0; 2; -5 ])
    D.settings;
  (* theme.name change with theme_names *)
  let theme_setting = List.hd D.settings in
  List.iter
    (fun (name, names) ->
      List.iter
        (fun direction ->
          List.iter
            (fun (sname, stored) ->
              out
                (Printf.sprintf "theme_change_%s_%d_%s" name direction sname)
                (opt_value
                   (D.setting_change ?theme_names:names stored theme_setting
                      direction)))
            [
              ("none", None);
              ("dark", Some (D.SString "dark"));
              ("other", Some (D.SString "other"));
            ])
        [ 1; -1; 0; 3 ])
    [
      ("none", None);
      ("empty", Some []);
      ("one", Some [ "opencode" ]);
      ("mixed", Some [ "Zeta"; "alpha"; "Beta"; "alpha"; "10x" ]);
    ];
  (* custom settings: labels shorter, empty values, partial step *)
  let customs =
    [
      D.setting ~title:"C1" ~category:"X" ~path:[ "c1" ] ~description:"d"
        ~default:(D.SString "a") ~values:(D.strings [ "a"; "b"; "c" ])
        ~labels:[ "only" ] ();
      D.setting ~title:"C2" ~category:"X" ~path:[] ~description:"d"
        ~default:(D.SBool true) ~values:[] ();
      D.setting ~title:"C3" ~category:"X" ~path:[ "c3" ] ~description:"d"
        ~default:(D.SNumber 5.0) ~step:1.0 ();
      D.setting ~title:"C4" ~category:"X" ~path:[ "c4" ] ~description:"d"
        ~default:(D.SNumber 5.0) ~step:1.0 ~min_value:0.0 ();
      D.setting ~title:"C5" ~category:"X" ~path:[ "c5" ] ~description:"d"
        ~default:(D.SString "x")
        ~format:(fun _ -> "FMT") ();
      D.setting ~title:"C6" ~category:"X" ~path:[ "theme"; "name" ]
        ~description:"d" ~default:(D.SString "opencode")
        ~values:(D.strings [ "a"; "b" ]) ();
    ]
  in
  List.iteri
    (fun i s ->
      out (Printf.sprintf "custom_setting_%d" i) (setting_s ~format_label:(Some "custom") s);
      List.iter
        (fun (name, stored) ->
          out (Printf.sprintf "custom_display_%d_%s" i name)
            (esc (D.setting_display stored s));
          List.iter
            (fun direction ->
              out
                (Printf.sprintf "custom_change_%d_%d_%s" i direction name)
                (opt_value (D.setting_change stored s direction)))
            [ 1; -1 ])
        [
          ("none", None);
          ("a", Some (D.SString "a"));
          ("c", Some (D.SString "c"));
          ("num5", Some (D.SNumber 5.0));
          ("bool", Some (D.SBool false));
        ])
    customs;
  (* config dialog *)
  let stored_map : (string * D.setting_value option) list =
    [
      ("theme.name", Some (D.SString "dracula"));
      ("animations", Some (D.SBool true));
      ("scroll.speed", Some (D.SNumber 2.675));
      ("attention.volume", Some (D.SNumber 0.455));
      ("session.sidebar", None);
      ("unknown.id", Some (D.SString "zzz"));
    ]
  in
  let stored_fn s =
    match List.assoc_opt (D.setting_id s) stored_map with
    | Some v -> v
    | None -> None
  in
  out "config_default" (dialog_s (D.config_dialog ~stored:stored_fn ()));
  out "config_legacy"
    (dialog_s (D.config_dialog ~new_designs:false ~stored:stored_fn ()));
  out "config_current_theme"
    (dialog_s (D.config_dialog ~current:"theme.name" ~stored:stored_fn ()));
  out "config_current_mid"
    (dialog_s (D.config_dialog ~current:"scroll.speed" ~stored:stored_fn ()));
  out "config_current_last"
    (dialog_s (D.config_dialog ~current:"debug.devtools" ~stored:stored_fn ()));
  out "config_current_invalid"
    (dialog_s (D.config_dialog ~current:"nope" ~stored:stored_fn ()));
  out "config_selected_override"
    (dialog_s
       (D.config_dialog ~current:"theme.name" ~selected_id:"animations"
          ~stored:stored_fn ()));
  out "config_legacy_current"
    (dialog_s
       (D.config_dialog ~new_designs:false ~current:"tabs.mode"
          ~stored:stored_fn ()));
  out "config_light"
    (dialog_s
       (D.config_dialog ~theme:Tui_theme.opencode_light ~color_enabled:false
          ~current:"mouse" ~stored:stored_fn ()));
  out "config_empty_stored"
    (dialog_s (D.config_dialog ~stored:(fun _ -> None) ()));
  (* rename *)
  List.iteri
    (fun i v -> out (Printf.sprintf "rename_confirm_%d" i) (opt_s (D.rename_confirm v)))
    [
      "";
      "   ";
      "  hello  ";
      "\t\n\r\x0c x y \x0c\r\n\t";
      "x";
      "  a  b  ";
    ];
  out "rename_error" (esc (D.rename_error "boom"));
  out "rename_error_empty" (esc (D.rename_error ""));
  (* usage *)
  let row1 =
    D.usage_row ~category:"OpenCode Go" ~description:"resets in 2h"
      ~footer:"42% used" ~value:"go:weekly" ~title:"Weekly" ()
  in
  let row2 =
    D.usage_row ~footer:"$3 left" ~footer_danger:true
      ~footer_selected_only:true ~value:"prov/model" ~title:"Model" ()
  in
  let row3 = D.usage_row ~value:"v" ~title:"t" () in
  let row_s (r : D.usage_row) =
    String.concat "|"
      [
        esc r.usage_value;
        esc r.usage_title;
        opt_s r.usage_category;
        opt_s r.usage_description;
        opt_s r.usage_footer;
        b01 r.usage_footer_danger;
        b01 r.usage_footer_selected_only;
      ]
  in
  out "usage_row1" (row_s row1);
  out "usage_row2" (row_s row2);
  out "usage_row3" (row_s row3);
  let view_s = function
    | D.Usage_loading_view -> "loading"
    | D.Usage_signed_out_view -> "signed_out"
    | D.Usage_limits_view { description; rows } ->
        "limits:" ^ esc description ^ ":" ^ lst (List.map row_s rows)
    | D.Usage_lines_view lines -> "lines:" ^ strs lines
  in
  out "usage_view_loading" (view_s D.Usage_loading_view);
  out "usage_view_signed" (view_s D.Usage_signed_out_view);
  out "usage_view_limits"
    (view_s (D.Usage_limits_view { description = "desc"; rows = [ row1; row2 ] }));
  out "usage_view_lines" (view_s (D.Usage_lines_view [ "a"; "b" ]));
  out "usage_dialog" (dialog_s (D.usage_dialog ~description:"Workspace" [ row1; row2; row3 ]));
  out "usage_dialog_empty_desc" (dialog_s (D.usage_dialog ~description:"" []));
  out "usage_dialog_light"
    (dialog_s
       (D.usage_dialog ~theme:Tui_theme.opencode_light ~color_enabled:false
          ~description:"d" [ row2 ]));
  let detail : D.usage_model_detail =
    {
      model_name = "gpt-x";
      left = Some "$3";
      resets = Some "tomorrow";
      short = true;
      reached = false;
      limits = [ ("$7", "$10", "weekly"); ("$1", "$2", "daily") ];
    }
  in
  out "usage_detail"
    (String.concat "|"
       [
         esc detail.model_name;
         opt_s detail.left;
         opt_s detail.resets;
         b01 detail.short;
         b01 detail.reached;
         lst
           (List.map
              (fun (a, b, c) -> esc a ^ "," ^ esc b ^ "," ^ esc c)
              detail.limits);
       ]);
  (* panels *)
  let help_p = D.help_panel "ctrl+p" in
  let status_p = D.status_panel mcp_servers in
  let debug_p =
    D.debug_panel ~new_designs:true ~copied:true (List.hd entry_cases)
  in
  let debug_p_legacy =
    D.debug_panel ~new_designs:false ~copied:false (List.hd entry_cases)
  in
  let usage_p = D.usage_panel [ "line1"; "line2" ] in
  out "panel_help" (panel_s help_p);
  out "panel_status" (panel_s status_p);
  out "panel_debug" (panel_s debug_p);
  out "panel_debug_legacy" (panel_s debug_p_legacy);
  out "panel_usage" (panel_s usage_p);
  out "panel_help_light"
    (panel_s
       (D.help_panel ~theme:Tui_theme.opencode_light ~color_enabled:false "F1"));
  let custom_theme =
    {
      Tui_theme.default with
      text_base = { r = 300; g = -5; b = 12; a = 255 };
      text_muted = Tui_theme.transparent;
      dialog_background_base = Tui_theme.transparent;
      dialog_background_raised_high = { r = 1; g = 2; b = 3; a = 0 };
    }
  in
  let custom_panels =
    [
      D.make_panel ~title:"T" [];
      D.make_panel ~title:"A very long title that exceeds the box width surely"
        ~close_label:"esc/enter/ctrl+c" [ "body" ];
      D.make_panel ~title:"" ~close_label:"" [ ""; "x" ];
      D.make_panel ~title:"Muted" ~muted_lines:[ 0; 2; 99; -1 ]
        [ "a"; "b"; "c" ];
      D.make_panel ~title:"Footer"
        ~footer_actions:[ ("ok", "enter"); ("cancel", "esc"); ("", "") ]
        [ "body" ];
      D.make_panel ~title:"Secondary" ~footer_secondary:2
        ~footer_actions:
          [
            ("one", "1");
            ("two", "2");
            ("three", "3");
            ("primary", "enter");
          ]
        [ "body" ];
      D.make_panel ~title:"Legacy" ~new_designs:false ~footer_secondary:1
        ~footer_actions:[ ("left", "l"); ("right", "r") ] [ "body" ];
      D.make_panel ~title:"Large" ~size:TD.Large [ "wide body" ];
      D.make_panel ~title:"Xlarge" ~size:TD.Xlarge [ "widest body" ];
      D.make_panel ~title:"NoColor" ~color_enabled:false
        ~footer_actions:[ ("ok", "enter") ] [ "plain" ];
      D.make_panel ~title:"CustomTheme" ~theme:custom_theme
        ~footer_actions:[ ("ok", "enter") ] [ "themed" ];
      D.make_panel ~title:"Unicode 会话"
        [ "• bullet ✓ check ○ circle → arrow … ellipsis ‹ › ⏎ ←/→";
          "中文中文中文中文中文中文中文中文中文中文中文中文中文中文中文中文中文中文";
          "e\xcc\x81 combining, flag \xf0\x9f\x87\xba\xf0\x9f\x87\xb8 end";
          "emoji \xf0\x9f\x91\xa8\xe2\x80\x8d\xf0\x9f\x91\xa9\xe2\x80\x8d\xf0\x9f\x91\xa7 family";
          "keycap 1\xe2\x83\xa3 vs16 \xe2\x9d\xa4\xef\xb8\x8f heart";
          "ansi \x1b[31mred\x1b[0m plain";
          "invalid \xff\xfe bytes";
          "tab\there" ];
      D.make_panel ~title:"Many"
        (List.init 30 (fun i -> Printf.sprintf "line %d" i));
    ]
  in
  List.iteri
    (fun i p ->
      out (Printf.sprintf "custom_panel_%d" i) (panel_s p);
      List.iter
        (fun (w, h) ->
          out
            (Printf.sprintf "render_%d_%dx%d" i w h)
            (render_s ~width:w ~height:h p))
        [
          (80, 24);
          (60, 20);
          (59, 20);
          (40, 16);
          (20, 10);
          (10, 8);
          (3, 5);
          (2, 4);
          (1, 1);
          (0, 0);
          (120, 40);
          (80, 3);
        ])
    custom_panels;
  List.iter
    (fun (name, p) ->
      List.iter
        (fun (w, h) ->
          out (Printf.sprintf "render_%s_%dx%d" name w h)
            (render_s ~width:w ~height:h p))
        [ (80, 24); (50, 18); (30, 12) ])
    [
      ("help", help_p);
      ("status", status_p);
      ("debug", debug_p);
      ("debug_legacy", debug_p_legacy);
      ("usage", usage_p);
    ];
  (* footer_cells direct *)
  let cell_cases =
    [
      (true, 0, 60, 80, 0, [ ("ok", "enter") ]);
      (true, 0, 60, 80, 1, [ ("a", "1"); ("b", "2"); ("c", "3") ]);
      (false, 0, 60, 80, 1, [ ("a", "1"); ("b", "2"); ("c", "3") ]);
      (true, 1, 88, 100, 2, [ ("one", ""); ("two", "x"); ("three", "y"); ("four", "z") ]);
      (true, 0, 40, 50, 3, [ ("alpha", "a"); ("beta", "b"); ("gamma", "g"); ("go", "enter") ]);
      (false, 0, 40, 50, 3, [ ("alpha", "a"); ("beta", "b"); ("gamma", "g"); ("go", "enter") ]);
      (true, 0, 60, 80, 5, [ ("a", "1") ]);
      (true, 0, 60, 80, -1, [ ("a", "1"); ("b", "2") ]);
      (true, 0, 20, 30, 0, []);
      (true, 0, 20, 30, 2, [ ("long title here", "key"); ("x", "y"); ("z", "") ]);
    ]
  in
  List.iteri
    (fun i (new_designs, inset, box_width, width, secondary, actions) ->
      out
        (Printf.sprintf "footer_cells_%d" i)
        (lst
           (List.map
              (fun (index, row, x, w) ->
                Printf.sprintf "%d,%d,%d,%d" index row x w)
              (TD.footer_cells ~new_designs ~inset ~box_width ~width
                 ~secondary actions))))
    cell_cases;
  (* text_width / truncate corpus *)
  let corpus =
    [
      "";
      "hello";
      "• ✓ ○ → … ‹ › ⏎ ←";
      "中文测试";
      "e\xcc\x81";
      "\xf0\x9f\x87\xba\xf0\x9f\x87\xb8";
      "\xf0\x9f\x87\xba";
      "1\xe2\x83\xa3";
      "\xe2\x9d\xa4\xef\xb8\x8f";
      "\xe2\x9d\xa4";
      "\xf0\x9f\x91\xa8\xe2\x80\x8d\xf0\x9f\x91\xa9\xe2\x80\x8d\xf0\x9f\x91\xa7";
      "\x1b[38;2;1;2;3mcolored\x1b[0m";
      "\x1b]8;;http://x\x07link\x1b]8;;\x07";
      "\x1b[31m";
      "a\x00b\x07c\x7fd";
      "\xff\xfe";
      "\xc3\x28";
      "\xe0\x80\x80";
      "\xed\xa0\x80";
      "\xf4\x90\x80\x80";
      "\xe0\xa4\x95\xe0\xa5\x8d\xe0\xa4\xb7";
      "\xe1\x84\x80\xe1\x85\xa1\xe1\x86\xa8";
      "\xea\xb0\x80";
      "\xd7\x91\xd6\xb0";
      "a\xe2\x80\x8db";
      "\xe2\x80\x8d";
      "hello world this is long";
      "中文中文中文中文";
      "mix中文mix中文mix";
    ]
  in
  List.iteri
    (fun i s ->
      out (Printf.sprintf "width_%d" i) (string_of_int (Tui.text_width s));
      List.iter
        (fun w ->
          out (Printf.sprintf "truncate_%d_%d" i w) (esc (Tui.truncate w s)))
        [ 0; 1; 2; 3; 5; 10; 100; -1 ])
    corpus
