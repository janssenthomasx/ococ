(* Differential oracle for tui_themes: runs the real
   lib/tui_themes.ml (with real json/tui_theme/fuzzy copies) and
   prints one line per case; the SLA harness mirrors it.
   Discovery cases use a fixed /tmp/tt_disc tree the oracle
   creates; the harness injects the same facts. *)
module TT = Tui_themes
module T = Tui_theme

(* NaN sign/payload is unobservable in SLA (GAPS.md G6), so
   canonicalize NaN bits on this side too. *)
let bits f =
  if Float.is_nan f then "7ff8000000000000"
  else Printf.sprintf "%Lx" (Int64.bits_of_float f)
let mode_s = function T.Light -> "light" | T.Dark -> "dark"
let color_s (c : T.color) = Printf.sprintf "%d,%d,%d,%d" c.r c.g c.b c.a
let colors_s cs = String.concat ";" (List.map color_s cs)
let scale_s scale =
  Printf.sprintf "%d[%s]" (List.length scale)
    (String.concat ";"
       (List.map (fun (step, c) -> Printf.sprintf "%d:%s" step (color_s c)) scale))
let stateful_s (s : T.stateful) =
  colors_s [ s.base; s.hovered; s.focused; s.pressed; s.selected; s.disabled ]
let feedback_s (f : T.feedback) = colors_s [ f.base; f.muted ]

let theme_s (t : T.t) =
  let hue =
    String.concat "/"
      (List.map scale_s
         [ t.hue.gray; t.hue.blue; t.hue.orange; t.hue.purple; t.hue.red;
           t.hue.green; t.hue.accent; t.hue.interactive; t.hue.neutral ])
  in
  let cat = String.concat "/" (List.map scale_s t.categorical) in
  let fields =
    [ t.text_base; t.text_muted; t.text_faint; t.text_selection ]
    @ [ t.text_action_primary.base; t.text_action_primary.hovered;
        t.text_action_primary.focused; t.text_action_primary.pressed;
        t.text_action_primary.selected; t.text_action_primary.disabled ]
    @ [ t.text_action_secondary.base; t.text_action_secondary.hovered;
        t.text_action_secondary.focused; t.text_action_secondary.pressed;
        t.text_action_secondary.selected; t.text_action_secondary.disabled ]
    @ [ t.text_action_destructive.base; t.text_action_destructive.hovered;
        t.text_action_destructive.focused; t.text_action_destructive.pressed;
        t.text_action_destructive.selected; t.text_action_destructive.disabled ]
    @ [ t.text_formfield.base; t.text_formfield.hovered;
        t.text_formfield.focused; t.text_formfield.pressed;
        t.text_formfield.selected; t.text_formfield.disabled ]
    @ [ t.text_feedback_error.base; t.text_feedback_error.muted;
        t.text_feedback_warning.base; t.text_feedback_warning.muted;
        t.text_feedback_success.base; t.text_feedback_success.muted;
        t.text_feedback_info.base; t.text_feedback_info.muted ]
    @ [ t.background_base; t.background_selection; t.background_raised_base;
        t.background_raised_high; t.background_raised_max ]
    @ [ t.background_action_primary.base; t.background_action_primary.hovered;
        t.background_action_primary.focused; t.background_action_primary.pressed;
        t.background_action_primary.selected; t.background_action_primary.disabled ]
    @ [ t.background_action_secondary.base; t.background_action_secondary.hovered;
        t.background_action_secondary.focused; t.background_action_secondary.pressed;
        t.background_action_secondary.selected; t.background_action_secondary.disabled ]
    @ [ t.background_action_destructive.base; t.background_action_destructive.hovered;
        t.background_action_destructive.focused; t.background_action_destructive.pressed;
        t.background_action_destructive.selected; t.background_action_destructive.disabled ]
    @ [ t.background_formfield.base; t.background_formfield.hovered;
        t.background_formfield.focused; t.background_formfield.pressed;
        t.background_formfield.selected; t.background_formfield.disabled ]
    @ [ t.background_feedback_error; t.background_feedback_warning;
        t.background_feedback_success; t.background_feedback_info;
        t.border_base; t.scrollbar_base ]
    @ [ t.diff.text_added; t.diff.text_removed; t.diff.text_context;
        t.diff.text_hunk_header; t.diff.background_added;
        t.diff.background_removed; t.diff.background_context;
        t.diff.highlight_added; t.diff.highlight_removed;
        t.diff.line_number_text; t.diff.line_number_background_added;
        t.diff.line_number_background_removed ]
    @ [ t.find_text_current; t.find_background_match; t.find_background_current ]
    @ [ t.syntax.comment; t.syntax.keyword; t.syntax.function_;
        t.syntax.variable; t.syntax.string_; t.syntax.number; t.syntax.type_;
        t.syntax.operator; t.syntax.punctuation ]
    @ [ t.markdown.text; t.markdown.heading; t.markdown.link;
        t.markdown.link_text; t.markdown.code; t.markdown.block_quote;
        t.markdown.emphasis; t.markdown.strong; t.markdown.horizontal_rule;
        t.markdown.list_item; t.markdown.list_enumeration; t.markdown.image;
        t.markdown.image_text; t.markdown.code_block ]
    @ [ t.dialog_background_base; t.dialog_background_raised_high;
        t.dialog_action_hovered; t.dialog_footer_text_muted ]
  in
  Printf.sprintf "%s|%s|hue:%s|cat:%d[%s]|f:%s" t.name (mode_s t.mode) hue
    (List.length t.categorical) cat (colors_s fields)

let result_s = function
  | Ok t -> "ok:" ^ theme_s t
  | Error e -> "err:" ^ e

let v1_s = function
  | Ok (r : TT.v1_resolved) ->
      Printf.sprintf "ok:op=%s,sel=%b[%s]" (bits r.thinking_opacity)
        r.has_selected_list_item_text
        (String.concat ";"
           (List.map (fun (k, c) -> k ^ "=" ^ color_s c) r.colors))
  | Error e -> "err:" ^ e

let parse s =
  match Json.parse s with Ok d -> d | Error e -> failwith (Json.error_to_string e)

let show label value = Printf.printf "%s=%s\n" label value

(* A complete minimal v1 theme document builder for probes. *)
let v1_doc ?(extra = "") ?(defs = "") overrides =
  let base =
    [ ("primary", "\"#3366cc\""); ("secondary", "\"#cc6633\"");
      ("accent", "\"#33cc66\""); ("error", "\"#cc3333\"");
      ("warning", "\"#cccc33\""); ("success", "\"#33cc33\"");
      ("info", "\"#3333cc\""); ("text", "\"#eeeeee\"");
      ("textMuted", "\"#999999\""); ("background", "\"#111111\"");
      ("backgroundPanel", "\"#1a1a1a\""); ("backgroundElement", "\"#222222\"");
      ("border", "\"#333333\""); ("borderActive", "\"#555555\"");
      ("borderSubtle", "\"#2a2a2a\""); ("diffAdded", "\"#00ff00\"");
      ("diffRemoved", "\"#ff0000\""); ("diffContext", "\"#888888\"");
      ("diffHunkHeader", "\"#888888\""); ("diffHighlightAdded", "\"#00ff88\"");
      ("diffHighlightRemoved", "\"#ff0088\""); ("diffAddedBg", "\"#002200\"");
      ("diffRemovedBg", "\"#220000\""); ("diffContextBg", "\"#1a1a1a\"");
      ("diffLineNumber", "\"#666666\""); ("diffAddedLineNumberBg", "\"#001100\"");
      ("diffRemovedLineNumberBg", "\"#110000\""); ("markdownText", "\"#eeeeee\"");
      ("markdownHeading", "\"#3366cc\""); ("markdownLink", "\"#3366cc\"");
      ("markdownLinkText", "\"#33cc66\""); ("markdownCode", "\"#33cc33\"");
      ("markdownBlockQuote", "\"#999999\""); ("markdownEmph", "\"#cccc33\"");
      ("markdownStrong", "\"#cc6633\""); ("markdownHorizontalRule", "\"#999999\"");
      ("markdownListItem", "\"#3366cc\""); ("markdownListEnumeration", "\"#33cc66\"");
      ("markdownImage", "\"#3366cc\""); ("markdownImageText", "\"#33cc66\"");
      ("markdownCodeBlock", "\"#eeeeee\""); ("syntaxComment", "\"#777777\"");
      ("syntaxKeyword", "\"#cc33cc\""); ("syntaxFunction", "\"#3366cc\"");
      ("syntaxVariable", "\"#eeeeee\""); ("syntaxString", "\"#33cc33\"");
      ("syntaxNumber", "\"#cccc33\""); ("syntaxType", "\"#33cccc\"");
      ("syntaxOperator", "\"#33cccc\""); ("syntaxPunctuation", "\"#eeeeee\"") ]
  in
  let fields =
    List.map
      (fun (k, v) -> (k, match List.assoc_opt k overrides with Some o -> o | None -> v))
      base
  in
  let theme =
    String.concat ","
      (List.map (fun (k, v) -> Printf.sprintf "\"%s\":%s" k v) fields)
  in
  parse
    (Printf.sprintf "{%s\"theme\":{%s%s}}" defs theme extra)

let () =
  (* --- ansi --- *)
  for code = -5 to 260 do
    Printf.printf "ansi:%d=%s\n" code (color_s (TT.ansi_to_rgba code))
  done;
  (* --- oklch primitives --- *)
  List.iter
    (fun v ->
      Printf.printf "clamp:%s=%s srgb:%s lin:%s cbrt:%s\n" (bits v)
        (bits (TT.clamp v 0.25 0.75)) (bits (TT.srgb_to_linear v))
        (bits (TT.linear_to_srgb v)) (bits (TT.cbrt v)))
    [ -1.0; -0.001; 0.0; 0.0031308; 0.04045; 0.04046; 0.1; 0.5; 0.75; 1.0; 2.0 ];
  let probe_colors =
    [ (0, 0, 0, 255); (255, 255, 255, 255); (255, 0, 0, 255);
      (0, 255, 0, 128); (0, 0, 255, 0); (18, 52, 86, 255);
      (200, 150, 20, 90); (128, 128, 128, 255); (1, 2, 3, 4);
      (254, 253, 252, 251) ]
  in
  List.iter
    (fun (r, g, b, a) ->
      let c = { T.r; g; b; a } in
      let o = TT.rgb_to_oklch c in
      Printf.printf "oklch:%s=%s,%s,%s lum:%s\n" (color_s c) (bits o.l)
        (bits o.c) (bits o.h) (bits (TT.luminance c)))
    probe_colors;
  List.iter
    (fun (l, c, h, a) ->
      let v = { TT.l; c; h } in
      let fit = TT.fit_oklch v in
      let fr, fg, fb = TT.oklch_to_rgb_float v in
      Printf.printf "fit:%s,%s,%s,%d=%s,%s,%s rgb:%s,%s,%s col:%s\n" (bits l)
        (bits c) (bits h) a (bits fit.l) (bits fit.c) (bits fit.h) (bits fr)
        (bits fg) (bits fb) (color_s (TT.oklch_to_color ~a v)))
    [ (0.5, 0.1, 30.0, 255); (0.5, 0.4, 30.0, 128); (1.5, 0.2, 720.0, 255);
      (-0.5, -0.1, -90.0, 0); (0.0, 0.0, 0.0, 255); (1.0, 0.0, 359.9, 255);
      (0.75, 0.15, 180.0, 200); (0.25, 0.3, 270.0, 255);
      (0.6, 0.02, 359.0, 255); (0.6, 0.02, 1.0, 255) ];
  List.iter
    (fun ((r1, g1, b1, a1), (r2, g2, b2, a2), amount) ->
      Printf.printf "interp:%s>%s@%s=%s\n"
        (color_s { T.r = r1; g = g1; b = b1; a = a1 })
        (color_s { T.r = r2; g = g2; b = b2; a = a2 })
        (bits amount)
        (color_s
           (TT.interpolate { T.r = r1; g = g1; b = b1; a = a1 }
              { T.r = r2; g = g2; b = b2; a = a2 } amount)))
    [ ((255, 0, 0, 255), (0, 0, 255, 255), 0.5);
      ((10, 20, 30, 0), (200, 210, 220, 255), 0.25);
      ((0, 0, 0, 255), (255, 255, 255, 255), 0.0);
      ((0, 0, 0, 255), (255, 255, 255, 255), 1.0);
      ((255, 128, 0, 100), (0, 128, 255, 200), 0.75);
      ((128, 128, 128, 255), (129, 129, 129, 255), 0.5) ];
  List.iter
    (fun mode ->
      Printf.printf "hue_scale:%s=%s\n" (mode_s mode)
        (scale_s (TT.hue_scale { T.r = 51; g = 102; b = 204; a = 200 } mode));
      Printf.printf "hue_angles:%s=%s\n" (mode_s mode)
        (String.concat ";"
           (List.map
              (fun (n, a) -> n ^ "=" ^ bits a)
              (TT.hue_reference_angles mode))))
    [ T.Light; T.Dark ];
  show "steps" (String.concat "," (List.map string_of_int TT.steps));
  show "chromatic" (String.concat "," TT.chromatic_hues);
  show "cat_tokens" (String.concat "," TT.categorical_tokens);
  (* --- builtin documents --- *)
  show "builtin_names" (String.concat "," TT.builtin_v1_names);
  show "builtin_count"
    (string_of_int (List.length TT.builtin_v1_documents));
  List.iter
    (fun (name, json) ->
      Printf.printf "doc:%s:len=%d parse=%b\n" name (String.length json)
        (TT.parse_document json <> None))
    TT.builtin_v1_documents;
  Printf.printf "classic:len=%d parse=%b\n"
    (String.length TT.opencode_classic_json)
    (TT.opencode_classic_document <> None);
  show "builtin_unknown"
    (match TT.builtin_v1 "nope" with Some _ -> "some" | None -> "none");
  show "parse_bad"
    (match TT.parse_document "{oops" with Some _ -> "some" | None -> "none");
  (* resolve every builtin in both modes, full theme dump *)
  List.iter
    (fun name ->
      List.iter
        (fun mode ->
          Printf.printf "builtin:%s:%s=%s\n" name (mode_s mode)
            (result_s (TT.resolve TT.empty_registry name mode)))
        [ T.Light; T.Dark ])
    (TT.builtin_v1_names @ [ "opencode"; "opencode-classic"; "system"; "nope"; "" ]);
  (* v1 colors for every builtin, both modes *)
  List.iter
    (fun name ->
      match TT.builtin_v1 name with
      | None -> ()
      | Some doc ->
          List.iter
            (fun mode ->
              Printf.printf "v1colors:%s:%s=%s\n" name (mode_s mode)
                (v1_s (TT.resolve_v1_colors doc mode)))
            [ T.Light; T.Dark ])
    TT.builtin_v1_names;
  (* --- v1 synthetic probes --- *)
  let v1_cases =
    [ ("plain", v1_doc []);
      ("transparent_bg", v1_doc [ ("background", "\"transparent\"") ]);
      ("none_bg", v1_doc [ ("background", "\"none\"") ]);
      ("ansi_num", v1_doc [ ("primary", "196"); ("accent", "42.9") ]);
      ("ansi_neg", v1_doc [ ("primary", "-3") ]);
      ("mode_obj",
       v1_doc
         [ ("primary", "{\"dark\":\"#101010\",\"light\":\"#f0f0f0\"}");
           ("text", "{\"dark\":\"#eeeeee\",\"light\":\"#111111\"}");
           ("background", "{\"dark\":\"#000000\",\"light\":\"#ffffff\"}") ]);
      ("mode_obj_missing", v1_doc [ ("primary", "{\"dark\":\"#101010\"}") ]);
      ("bad_hex", v1_doc [ ("primary", "\"#12\"") ]);
      ("bad_hex_chars", v1_doc [ ("primary", "\"#gggggg\"") ]);
      ("short_hex", v1_doc [ ("primary", "\"#abc\""); ("accent", "\"#abcd\"");
                             ("error", "\"#aabbccdd\"") ]);
      ("missing_ref", v1_doc [ ("primary", "\"nosuch\"") ]);
      ("bool_color", v1_doc [ ("primary", "true") ]);
      ("null_color", v1_doc [ ("primary", "null") ]);
      ("array_color", v1_doc [ ("primary", "[1]") ]);
      ("opacity", v1_doc ~extra:",\"thinkingOpacity\":0.25" []);
      ("opacity_str", v1_doc ~extra:",\"thinkingOpacity\":\"0.25\"" []);
      ("opacity_int", v1_doc ~extra:",\"thinkingOpacity\":2" []);
      ("selected", v1_doc ~extra:",\"selectedListItemText\":\"#010203\"" []);
      ("menu", v1_doc ~extra:",\"backgroundMenu\":\"#040506\"" []);
      ("light_theme",
       v1_doc
         [ ("text", "\"#111111\""); ("background", "\"#ffffff\"");
           ("backgroundPanel", "\"#f0f0f0\"");
           ("backgroundElement", "\"#e0e0e0\""); ("textMuted", "\"#666666\"") ]);
      ("gray_tokens",
       v1_doc
         [ ("primary", "\"#808080\""); ("secondary", "\"#7f7f7f\"");
           ("accent", "\"#909090\""); ("error", "\"#707070\"");
           ("warning", "\"#606060\""); ("success", "\"#a0a0a0\"");
           ("info", "\"#505050\"") ]);
      ("alpha_tokens",
       v1_doc
         [ ("primary", "\"#3366cc00\""); ("backgroundPanel", "\"transparent\"");
           ("backgroundElement", "\"transparent\"");
           ("background", "\"transparent\"") ]) ]
  in
  List.iter
    (fun (label, doc) ->
      List.iter
        (fun mode ->
          Printf.printf "v1case:%s:%s:colors=%s\n" label (mode_s mode)
            (v1_s (TT.resolve_v1_colors doc mode));
          Printf.printf "v1case:%s:%s:resolve=%s\n" label (mode_s mode)
            (result_s (TT.resolve_v1 ~name:label doc mode)))
        [ T.Light; T.Dark ])
    v1_cases;
  let defs_doc =
    v1_doc
      ~defs:"\"defs\":{\"brand\":\"#123456\",\"alias\":\"brand\",\"loop1\":\"loop2\",\"loop2\":\"loop1\",\"self\":\"self\"},"
      [ ("primary", "\"alias\""); ("accent", "\"brand\"") ]
  in
  show "v1_defs" (result_s (TT.resolve_v1 ~name:"defs" defs_doc T.Dark));
  let circ_doc =
    v1_doc ~defs:"\"defs\":{\"loop1\":\"loop2\",\"loop2\":\"loop1\"},"
      [ ("primary", "\"loop1\"") ]
  in
  show "v1_circular" (v1_s (TT.resolve_v1_colors circ_doc T.Dark));
  let self_doc =
    v1_doc ~defs:"\"defs\":{\"self\":\"self\"}," [ ("primary", "\"self\"") ]
  in
  show "v1_selfref" (v1_s (TT.resolve_v1_colors self_doc T.Dark));
  (* theme-key reference chain (diffLineNumber -> textMuted style) *)
  let chain_doc = v1_doc [ ("diffLineNumber", "\"textMuted\"") ] in
  show "v1_chain" (v1_s (TT.resolve_v1_colors chain_doc T.Dark));
  (* invalid documents *)
  List.iter
    (fun (label, doc) ->
      Printf.printf "v1doc:%s=%s / %s\n" label
        (try v1_s (TT.resolve_v1_colors doc T.Dark)
         with Not_found -> "raised:Not_found")
        (try result_s (TT.resolve_v1 ~name:label doc T.Dark)
         with Not_found -> "raised:Not_found"))
    [ ("empty_obj", parse "{}"); ("theme_str", parse "{\"theme\":\"x\"}");
      ("array", parse "[]"); ("null", parse "null");
      ("theme_empty", parse "{\"theme\":{}}");
      ("defs_only", parse "{\"defs\":{\"a\":\"#fff\"}}") ];
  (* missing background: Not_found inside resolve_v1_colors,
     caught by resolve *)
  let no_bg = parse "{\"theme\":{\"primary\":\"#fff\",\"text\":\"#eee\"}}" in
  show "v1_no_bg_direct"
    (try v1_s (TT.resolve_v1_colors no_bg T.Dark)
     with Not_found -> "raised:Not_found");
  let reg_no_bg = TT.set_custom_themes TT.empty_registry [ ("nobg", no_bg) ] in
  show "v1_no_bg_resolve" (result_s (TT.resolve reg_no_bg "nobg" T.Dark));
  (* migrate / infer / neutral / dialog direct *)
  (match TT.resolve_v1_colors (v1_doc []) T.Dark with
   | Ok resolved ->
       show "detect" (mode_s (TT.detect_mode resolved));
       show "neutral" (scale_s (TT.neutral_scale resolved));
       let by_token, by_hue = TT.infer_hues resolved in
       show "infer_token"
         (String.concat ";" (List.map (fun (a, b) -> a ^ ">" ^ b) by_token));
       show "infer_hue"
         (String.concat ";"
            (List.map (fun (a, c) -> a ^ "=" ^ color_s c) by_hue));
       show "dialog_bg" (color_s (TT.dialog_background resolved));
       show "selected_fg"
         (color_s
            (TT.selected_foreground resolved { T.r = 200; g = 200; b = 200; a = 255 }));
       show "migrate_light"
         (theme_s (TT.migrate_v1 ~name:"mig" resolved T.Light));
       show "v1_get_primary" (color_s (TT.v1_get resolved "primary"));
       show "v1_get_missing"
         (try color_s (TT.v1_get resolved "nope")
          with Not_found -> "raised:Not_found")
   | Error e -> show "migrate_setup" ("err:" ^ e));
  (* --- v2 synthetic probes --- *)
  let v2_doc =
    parse
      {|{"base":{"hue":{"gray":{"100":"#101010","200":"#202020","300":"#303030","400":"#404040","500":"#505050","600":"#606060","700":"#707070","800":"#808080","900":"#909090"},"blue":"$hue.gray","accent":"$hue.blue"},"categorical":["gray","blue","missing",42],"text":{"base":"$hue.gray.200","muted":"#a0a0a0","action":{"primary":{"base":"#111111","$hovered":"#222222","$focused":"$text.base"}}},"background":{"base":"#000000","raised":{"base":"#0a0a0a"}}},"dark":{"text":{"muted":"#b0b0b0"}},"light":{"background":{"base":"#ffffff"}}}|}
  in
  List.iter
    (fun mode ->
      Printf.printf "v2:%s=%s\n" (mode_s mode)
        (result_s (TT.resolve_v2 ~name:"v2probe" v2_doc mode)))
    [ T.Light; T.Dark ];
  List.iter
    (fun (label, doc) ->
      Printf.printf "v2case:%s=%s\n" label
        (result_s (TT.resolve_v2 ~name:label doc T.Dark)))
    [ ("empty", parse "{}");
      ("base_only", parse "{\"base\":{\"text\":{\"base\":\"#123456\"}}}");
      ("bad_hex", parse "{\"base\":{\"text\":{\"base\":\"#12\"}}}");
      ("transparent", parse "{\"base\":{\"text\":{\"base\":\"transparent\"}}}");
      ("missing_ref", parse "{\"base\":{\"text\":{\"base\":\"$nope.deep\"}}}");
      ("circular",
       parse "{\"base\":{\"text\":{\"base\":\"$text.base\"}}}");
      ("ref_chain",
       parse
         "{\"base\":{\"text\":{\"base\":\"$other\"},\"other\":\"$deep.value\",\"deep\":{\"value\":\"#abcdef\"}}}");
      ("ref_into_ref",
       parse
         "{\"base\":{\"text\":{\"base\":\"#111111\"},\"alias\":\"$text\",\"copy\":\"$alias.base\"}}");
      ("number_color", parse "{\"base\":{\"text\":{\"base\":42}}}");
      ("hue_alias_cycle",
       parse
         "{\"base\":{\"hue\":{\"gray\":\"$hue.blue\",\"blue\":\"$hue.gray\"},\"text\":{\"base\":\"#111111\"}}}");
      ("hue_partial",
       parse
         "{\"base\":{\"hue\":{\"gray\":{\"200\":\"#222222\",\"bad\":\"#000000\"}},\"text\":{\"base\":\"#111111\"}}}") ];
  (* deep_merge *)
  List.iter
    (fun (label, a, b) ->
      Printf.printf "merge:%s=%s\n" label
        (Json.to_string (TT.deep_merge (parse a) (parse b))))
    [ ("nested", "{\"a\":{\"x\":1,\"y\":2},\"b\":1}", "{\"a\":{\"y\":3,\"z\":4}}");
      ("scalar_over", "{\"a\":{\"x\":1}}", "{\"a\":5}");
      ("obj_over_scalar", "{\"a\":5}", "{\"a\":{\"x\":1}}");
      ("array_over", "{\"a\":[1,2]}", "{\"a\":[3]}");
      ("empty", "{}", "{\"a\":1}");
      ("order", "{\"a\":1,\"b\":2,\"c\":3}", "{\"b\":9,\"d\":4}") ];
  (* --- registry --- *)
  let custom_v1 = v1_doc [ ("primary", "\"#ff00ff\"") ] in
  let custom_v2 = parse "{\"base\":{\"text\":{\"base\":\"#00ff00\"}}}" in
  let not_theme = parse "{\"other\":true}" in
  let reg =
    TT.set_custom_themes TT.empty_registry
      [ ("mine", custom_v1); ("opencode", custom_v2); ("aura", custom_v2);
        ("junk", not_theme); ("system", custom_v1);
        ("Caf\195\169", custom_v1); ("apple", custom_v1);
        ("Apple", custom_v1); ("10x", custom_v1); ("_under", custom_v1);
        ("zebra", custom_v1) ]
  in
  show "reg_names" (String.concat "," (TT.all_names reg));
  show "reg_list" (String.concat "," (TT.theme_list reg));
  show "reg_empty_names" (String.concat "," (TT.all_names TT.empty_registry));
  show "reg_empty_list" (String.concat "," (TT.theme_list TT.empty_registry));
  List.iter
    (fun name ->
      Printf.printf "has:%s=%b\n" name (TT.has_theme reg name))
    [ "mine"; "opencode"; "system"; "aura"; "junk"; "nope"; ""; "Apple" ];
  List.iter
    (fun name ->
      Printf.printf "reg_resolve:%s=%s\n" name
        (result_s (TT.resolve reg name T.Dark)))
    [ "mine"; "opencode"; "aura"; "system"; "junk" ];
  let reg_system =
    TT.set_system_theme reg (Some (parse "{\"theme\":{\"primary\":\"#010101\"}}"))
  in
  show "reg_system_override"
    (result_s (TT.resolve reg_system "system" T.Dark));
  let reg_system2 = TT.set_system_theme TT.empty_registry (Some custom_v2) in
  show "reg_system_v2" (result_s (TT.resolve reg_system2 "system" T.Light));
  show "reg_system_none"
    (result_s
       (TT.resolve (TT.set_system_theme reg_system2 None) "system" T.Dark));
  List.iter
    (fun (label, doc) ->
      Printf.printf "is_source:%s=%b\n" label (TT.is_theme_source doc))
    [ ("theme", parse "{\"theme\":{}}"); ("base", parse "{\"base\":{}}");
      ("both", parse "{\"theme\":{},\"base\":{}}");
      ("neither", parse "{\"x\":1}"); ("array", parse "[]");
      ("str", parse "\"theme\""); ("null", parse "null") ];
  show "list_title" TT.theme_list_title;
  show "list_placeholder" TT.theme_list_placeholder;
  show "resolve_source_v1"
    (result_s (TT.resolve_source ~name:"src" custom_v1 T.Dark));
  show "resolve_source_v2"
    (result_s (TT.resolve_source ~name:"src" custom_v2 T.Dark));
  (* --- discovery over a real /tmp tree --- *)
  let root = "/tmp/tt_disc" in
  let sh cmd = ignore (Sys.command cmd) in
  sh ("rm -rf " ^ root);
  sh ("mkdir -p " ^ root ^ "/cfg/themes " ^ root ^ "/work/.opencode/themes "
      ^ root ^ "/work/sub/.opencode/themes " ^ root ^ "/cfg/themes/dir.json");
  let write path content =
    let oc = open_out_bin path in
    output_string oc content;
    close_out oc
  in
  write (root ^ "/cfg/themes/alpha.json")
    "{\"theme\":{\"primary\":\"#111111\",\"text\":\"#eeeeee\",\"background\":\"#000000\",\"backgroundPanel\":\"#111111\",\"backgroundElement\":\"#222222\",\"textMuted\":\"#999999\"}}";
  write (root ^ "/cfg/themes/beta.json") "{\"base\":{\"text\":{\"base\":\"#222222\"}}}";
  write (root ^ "/cfg/themes/notes.txt") "ignored";
  write (root ^ "/work/.opencode/themes/alpha.json")
    "{\"base\":{\"text\":{\"base\":\"#333333\"}}}";
  write (root ^ "/work/sub/.opencode/themes/gamma.json")
    "{\"base\":{\"text\":{\"base\":\"#444444\"}}}";
  write (root ^ "/work/sub/.opencode/themes/broken.json") "{oops";
  let dirs =
    TT.config_directories ~config:(root ^ "/cfg") ~cwd:(root ^ "/work/sub")
  in
  show "config_dirs" (String.concat "," dirs);
  show "config_dirs_root"
    (String.concat ","
       (TT.config_directories ~config:"/cfg" ~cwd:"/"));
  show "config_dirs_dup"
    (String.concat ","
       (TT.config_directories ~config:"/.opencode" ~cwd:"/a/b"));
  Unix.chdir (root ^ "/work");
  show "config_dirs_relative"
    (String.concat ","
       (TT.config_directories ~config:(root ^ "/cfg") ~cwd:"sub"));
  Unix.chdir "/";
  let themes, errors = TT.discover_themes dirs in
  show "discover_names" (String.concat "," (List.map fst themes));
  show "discover_errors"
    (String.concat ";" (List.map (fun (f, e) -> f ^ "=" ^ e) errors));
  List.iter
    (fun (name, doc) ->
      Printf.printf "discover_doc:%s=%s\n" name (Json.to_string doc))
    themes;
  let themes2, errors2 =
    TT.discover_themes [ root ^ "/cfg"; root ^ "/missing"; root ^ "/work/.opencode" ]
  in
  show "discover2_names" (String.concat "," (List.map fst themes2));
  show "discover2_errors"
    (String.concat ";" (List.map (fun (f, e) -> f ^ "=" ^ e) errors2));
  let reg_disc, ok_disc =
    TT.discover_registry ~config:(root ^ "/cfg") ~cwd:(root ^ "/work")
  in
  Printf.printf "discover_registry:ok=%b names=%s\n" ok_disc
    (String.concat "," (TT.all_names reg_disc));
  let reg_disc2, ok_disc2 =
    TT.discover_registry ~config:(root ^ "/cfg") ~cwd:(root ^ "/work/sub")
  in
  Printf.printf "discover_registry_broken:ok=%b names=%s\n" ok_disc2
    (String.concat "," (TT.all_names reg_disc2));
  (* --- system theme --- *)
  let sys_cases =
    [ ("empty", { TT.default_background = None; default_foreground = None;
                  palette = [] });
      ("dark_bg", { TT.default_background = Some "#101018";
                    default_foreground = Some "#e0e0e0"; palette = [] });
      ("light_bg", { TT.default_background = Some "#f5f5f5";
                     default_foreground = None;
                     palette = [ Some "#000000"; Some "#aa0000"; None;
                                 Some "#aaaa00" ] });
      ("black", { TT.default_background = Some "#000000";
                  default_foreground = Some "#ffffff"; palette = [] });
      ("white", { TT.default_background = Some "#ffffff";
                  default_foreground = Some "#000000"; palette = [] });
      ("full_palette",
       { TT.default_background = None; default_foreground = None;
         palette =
           List.init 16 (fun i -> Some (Printf.sprintf "#%02x%02x%02x" (i * 16) (255 - i * 16) 128)) }) ]
  in
  List.iter
    (fun (label, colors) ->
      Printf.printf "terminal_mode:%s=%s\n" label
        (match TT.terminal_mode colors with
         | Some m -> mode_s m
         | None -> "none");
      List.iter
        (fun mode ->
          let doc = TT.generate_system colors mode in
          Printf.printf "system:%s:%s=%s\n" label (mode_s mode)
            (Json.to_string doc);
          Printf.printf "system_resolve:%s:%s=%s\n" label (mode_s mode)
            (result_s (TT.resolve_source ~name:"system" doc mode)))
        [ T.Light; T.Dark ])
    sys_cases;
  List.iter
    (fun (bg, is_dark) ->
      Printf.printf "gray:%s:%b=%s muted:%s\n" (color_s bg) is_dark
        (scale_s (TT.generate_gray_scale bg is_dark))
        (color_s (TT.generate_muted_text bg is_dark)))
    [ ({ T.r = 0; g = 0; b = 0; a = 255 }, true);
      ({ T.r = 255; g = 255; b = 255; a = 255 }, false);
      ({ T.r = 16; g = 16; b = 24; a = 255 }, true);
      ({ T.r = 240; g = 240; b = 240; a = 255 }, false);
      ({ T.r = 128; g = 64; b = 32; a = 255 }, true);
      ({ T.r = 128; g = 64; b = 32; a = 255 }, false);
      ({ T.r = 5; g = 5; b = 5; a = 255 }, false);
      ({ T.r = 250; g = 250; b = 250; a = 255 }, true) ];
  show "terminal_mode_bad"
    (try
       match
         TT.terminal_mode
           { TT.default_background = Some "red"; default_foreground = None;
             palette = [] }
       with
       | Some m -> mode_s m
       | None -> "none"
     with Invalid_argument msg -> "raised:" ^ msg);
  show "generate_system_bad"
    (try
       Json.to_string
         (TT.generate_system
            { TT.default_background = Some "#12"; default_foreground = None;
              palette = [] }
            T.Dark)
     with Invalid_argument msg -> "raised:" ^ msg);
  (* --- config selection --- *)
  List.iter
    (fun (label, cfg, terminal) ->
      Printf.printf "config:%s:mode=%s name=%s resolve=%s\n" label
        (mode_s (TT.select_mode cfg ~terminal)) (TT.select_name cfg)
        (result_s (TT.resolve_configured reg cfg ~terminal)))
    [ ("empty", { TT.name = None; mode = None }, None);
      ("dark_lock", { TT.name = Some "mine"; mode = Some "dark" }, Some T.Light);
      ("light_lock", { TT.name = Some ""; mode = Some "light" }, Some T.Dark);
      ("bad_mode", { TT.name = Some "aura"; mode = Some "auto" }, Some T.Light);
      ("terminal_dark", { TT.name = None; mode = None }, Some T.Dark);
      ("unknown_name", { TT.name = Some "nope"; mode = Some "dark" }, None) ]
