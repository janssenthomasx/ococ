(* tui_theme oracle: real lib/tui_theme.ml, full token dumps. *)

let esc s =
  let b = Buffer.create (String.length s * 2) in
  String.iter
    (fun c ->
      let n = Char.code c in
      if n >= 32 && n <= 126 && c <> '\\' && c <> '|' then Buffer.add_char b c
      else Buffer.add_string b (Printf.sprintf "\\x%02x" n))
    s;
  Buffer.contents b

let line tag label value = Printf.printf "%s|%s|%s\n" tag label value
let bstr b = if b then "true" else "false"
let hex c = Tui_theme.to_hex c

let stateful_s (s : Tui_theme.stateful) =
  String.concat ","
    [
      hex s.base; hex s.hovered; hex s.focused; hex s.pressed; hex s.selected;
      hex s.disabled;
    ]

let feedback_s (f : Tui_theme.feedback) = hex f.base ^ "," ^ hex f.muted

let scale_s (scale : Tui_theme.hue_scale) =
  String.concat ","
    (List.map (fun (step, c) -> string_of_int step ^ "=" ^ hex c) scale)

let theme_dump tag (t : Tui_theme.t) =
  line tag "name" t.name;
  line tag "mode" (Tui_theme.mode_to_string t.mode);
  line tag "hue.gray" (scale_s t.hue.gray);
  line tag "hue.blue" (scale_s t.hue.blue);
  line tag "hue.orange" (scale_s t.hue.orange);
  line tag "hue.purple" (scale_s t.hue.purple);
  line tag "hue.red" (scale_s t.hue.red);
  line tag "hue.green" (scale_s t.hue.green);
  line tag "hue.accent" (scale_s t.hue.accent);
  line tag "hue.interactive" (scale_s t.hue.interactive);
  line tag "hue.neutral" (scale_s t.hue.neutral);
  line tag "categorical"
    (String.concat ";" (List.map scale_s t.categorical));
  line tag "text"
    (String.concat ","
       [ hex t.text_base; hex t.text_muted; hex t.text_faint; hex t.text_selection ]);
  line tag "text_action_primary" (stateful_s t.text_action_primary);
  line tag "text_action_secondary" (stateful_s t.text_action_secondary);
  line tag "text_action_destructive" (stateful_s t.text_action_destructive);
  line tag "text_formfield" (stateful_s t.text_formfield);
  line tag "text_feedback"
    (String.concat ";"
       [
         feedback_s t.text_feedback_error;
         feedback_s t.text_feedback_warning;
         feedback_s t.text_feedback_success;
         feedback_s t.text_feedback_info;
       ]);
  line tag "background"
    (String.concat ","
       [
         hex t.background_base;
         hex t.background_selection;
         hex t.background_raised_base;
         hex t.background_raised_high;
         hex t.background_raised_max;
       ]);
  line tag "background_action_primary" (stateful_s t.background_action_primary);
  line tag "background_action_secondary" (stateful_s t.background_action_secondary);
  line tag "background_action_destructive" (stateful_s t.background_action_destructive);
  line tag "background_formfield" (stateful_s t.background_formfield);
  line tag "background_feedback"
    (String.concat ","
       [
         hex t.background_feedback_error;
         hex t.background_feedback_warning;
         hex t.background_feedback_success;
         hex t.background_feedback_info;
       ]);
  line tag "border_scrollbar" (hex t.border_base ^ "," ^ hex t.scrollbar_base);
  let d = t.diff in
  line tag "diff"
    (String.concat ","
       [
         hex d.text_added; hex d.text_removed; hex d.text_context;
         hex d.text_hunk_header; hex d.background_added; hex d.background_removed;
         hex d.background_context; hex d.highlight_added; hex d.highlight_removed;
         hex d.line_number_text; hex d.line_number_background_added;
         hex d.line_number_background_removed;
       ]);
  line tag "find"
    (String.concat ","
       [ hex t.find_text_current; hex t.find_background_match; hex t.find_background_current ]);
  let s = t.syntax in
  line tag "syntax"
    (String.concat ","
       [
         hex s.comment; hex s.keyword; hex s.function_; hex s.variable;
         hex s.string_; hex s.number; hex s.type_; hex s.operator;
         hex s.punctuation;
       ]);
  let m = t.markdown in
  line tag "markdown"
    (String.concat ","
       [
         hex m.text; hex m.heading; hex m.link; hex m.link_text; hex m.code;
         hex m.block_quote; hex m.emphasis; hex m.strong; hex m.horizontal_rule;
         hex m.list_item; hex m.list_enumeration; hex m.image; hex m.image_text;
         hex m.code_block;
       ]);
  line tag "dialog"
    (String.concat ","
       [
         hex t.dialog_background_base; hex t.dialog_background_raised_high;
         hex t.dialog_action_hovered; hex t.dialog_footer_text_muted;
       ])

let () =
  line "mode" "m00" (Tui_theme.mode_to_string Tui_theme.Light);
  line "mode" "m01" (Tui_theme.mode_to_string Tui_theme.Dark);
  let mode_of label s =
    line "mode" label
      (match Tui_theme.mode_of_string s with
       | Some m -> Tui_theme.mode_to_string m
       | None -> "none")
  in
  mode_of "m02" "light";
  mode_of "m03" "dark";
  mode_of "m04" "Light";
  mode_of "m05" "";
  mode_of "m06" "light ";
  mode_of "m07" "auto";
  let rgb_case label r g b =
    let c = Tui_theme.rgb r g b in
    line "rgb" label
      (Printf.sprintf "%d,%d,%d,%d|%s|%s" c.r c.g c.b c.a (hex c)
         (bstr (Tui_theme.is_transparent c)))
  in
  rgb_case "r00" 0 0 0;
  rgb_case "r01" 255 128 7;
  rgb_case "r02" (-5) 300 128;
  rgb_case "r03" 256 256 256;
  line "rgb" "r04"
    (let c = Tui_theme.transparent in
     Printf.sprintf "%d,%d,%d,%d|%s|%s" c.r c.g c.b c.a (hex c)
       (bstr (Tui_theme.is_transparent c)));
  let hex_case label s =
    line "ofhex" label
      (try
         let c = Tui_theme.of_hex s in
         Printf.sprintf "ok|%d,%d,%d,%d|%s" c.r c.g c.b c.a (hex c)
       with Invalid_argument msg -> "err|" ^ esc msg)
  in
  hex_case "h00" "transparent";
  hex_case "h01" "#abc";
  hex_case "h02" "#abcd";
  hex_case "h03" "#aabbcc";
  hex_case "h04" "#aabbccdd";
  hex_case "h05" "#ABC";
  hex_case "h06" "#12";
  hex_case "h07" "#12345";
  hex_case "h08" "#1234567";
  hex_case "h09" "abc";
  hex_case "h10" "";
  hex_case "h11" "#";
  hex_case "h12" "#ggg";
  hex_case "h13" "#12g";
  hex_case "h14" "#12345g";
  hex_case "h15" "#gggggg";
  hex_case "h16" "#aabbccddx";
  hex_case "h17" "transparentx";
  hex_case "h18" "#abcdef12";
  hex_case "h19" "#00000000";
  hex_case "h20" "#fff";
  hex_case "h21" "#ffff";
  hex_case "h22" "#000";
  hex_case "h23" "#12345678";
  hex_case "h24" "#Ff00Aa";
  hex_case "h25" "#12 456";
  let tohex_case label (c : Tui_theme.color) = line "tohex" label (hex c) in
  tohex_case "x00" { r = 1; g = 2; b = 3; a = 255 };
  tohex_case "x01" { r = 1; g = 2; b = 3; a = 0 };
  tohex_case "x02" { r = 1; g = 2; b = 3; a = 128 };
  tohex_case "x03" { r = 300; g = -1; b = 16; a = 255 };
  tohex_case "x04" { r = 255; g = 255; b = 255; a = 254 };
  tohex_case "x05" { r = 0; g = 0; b = 0; a = 256 };
  let tint_case label base overlay alpha =
    line "tint" label (hex (Tui_theme.tint base overlay alpha))
  in
  let black = Tui_theme.rgb 0 0 0 and white = Tui_theme.rgb 255 255 255 in
  tint_case "t00" black white 0.0;
  tint_case "t01" black white 0.5;
  tint_case "t02" black white 1.0;
  tint_case "t03" black white (-0.5);
  tint_case "t04" black white 1.5;
  tint_case "t05" black white Float.nan;
  tint_case "t06" black white 0.25;
  tint_case "t07" black white (1.0 /. 3.0);
  tint_case "t08" white black 0.5;
  tint_case "t09" (Tui_theme.rgb 10 20 30) (Tui_theme.rgb 200 100 50) 0.3;
  tint_case "t10" (Tui_theme.rgb 0 0 0) (Tui_theme.rgb 1 1 1) 0.5;
  tint_case "t11" (Tui_theme.rgb 0 0 0) (Tui_theme.rgb 3 3 3) 0.5;
  tint_case "t12" { r = 300; g = -5; b = 128; a = 255 } white 0.5;
  tint_case "t13" black white Float.infinity;
  tint_case "t14" black white Float.neg_infinity;
  let st_case label s =
    line "stateful" label
      (String.concat ","
         (List.map
            (fun state -> hex (Tui_theme.stateful_get s state))
            [
              Tui_theme.Base; Tui_theme.Hovered; Tui_theme.Focused;
              Tui_theme.Pressed; Tui_theme.Selected; Tui_theme.Disabled;
            ]))
  in
  st_case "s00" (Tui_theme.stateful (Tui_theme.rgb 1 2 3));
  st_case "s01"
    (Tui_theme.stateful ~hovered:(Tui_theme.rgb 9 9 9) (Tui_theme.rgb 1 2 3));
  st_case "s02"
    (Tui_theme.stateful ~focused:(Tui_theme.rgb 4 5 6)
       ~disabled:(Tui_theme.rgb 7 8 9) (Tui_theme.rgb 1 2 3));
  st_case "s03"
    (Tui_theme.stateful ~hovered:(Tui_theme.rgb 10 0 0)
       ~focused:(Tui_theme.rgb 20 0 0) ~pressed:(Tui_theme.rgb 30 0 0)
       ~selected:(Tui_theme.rgb 40 0 0) ~disabled:(Tui_theme.rgb 50 0 0)
       (Tui_theme.rgb 1 2 3));
  let hue_case label scale step =
    line "hueget" label
      (try hex (Tui_theme.hue_get scale step) with Not_found -> "notfound")
  in
  hue_case "g00" Tui_theme.dark_hue.gray 100;
  hue_case "g01" Tui_theme.dark_hue.gray 900;
  hue_case "g02" Tui_theme.dark_hue.gray 150;
  hue_case "g03" Tui_theme.light_hue.blue 400;
  hue_case "g04" Tui_theme.light_hue.blue 0;
  hue_case "g05" Tui_theme.light_hue.blue 1000;
  hue_case "g06" Tui_theme.dark_hue.accent 400;
  hue_case "g07" Tui_theme.dark_hue.neutral 500;
  theme_dump "dark" Tui_theme.opencode_dark;
  theme_dump "light" Tui_theme.opencode_light;
  theme_dump "default" Tui_theme.default;
  let shift_case label theme color amount =
    line "shift" label
      (Printf.sprintf "%s|%s|%s"
         (hex (Tui_theme.shift theme color amount))
         (hex (Tui_theme.increase theme color amount))
         (hex (Tui_theme.decrease theme color amount)))
  in
  let dark = Tui_theme.opencode_dark and light = Tui_theme.opencode_light in
  shift_case "k00" dark (Tui_theme.hue_get dark.hue.gray 300) 1;
  shift_case "k01" dark (Tui_theme.hue_get dark.hue.gray 300) (-1);
  shift_case "k02" dark (Tui_theme.hue_get dark.hue.blue 400) 10;
  shift_case "k03" dark (Tui_theme.hue_get dark.hue.blue 400) (-10);
  shift_case "k04" dark (Tui_theme.hue_get dark.hue.blue 400) 0;
  shift_case "k05" dark (Tui_theme.of_hex "#123456") 3;
  shift_case "k06" dark Tui_theme.transparent 3;
  shift_case "k07" dark { (Tui_theme.hue_get dark.hue.blue 400) with a = 128 } 1;
  shift_case "k08" light (Tui_theme.hue_get light.hue.green 500) 2;
  shift_case "k09" light (Tui_theme.hue_get light.hue.gray 900) (-3);
  shift_case "k10" dark (Tui_theme.hue_get dark.hue.red 100) 100;
  shift_case "k11" dark (Tui_theme.hue_get dark.hue.red 900) (-100);
  shift_case "k12" dark (Tui_theme.of_hex "#808080") 1;
  shift_case "k13" light (Tui_theme.of_hex "#808080") (-1);
  let fg_case label c =
    line "fgcode" label
      (esc (Tui_theme.fg_code c) ^ "|" ^ esc (Tui_theme.bg_code c))
  in
  fg_case "a00" (Tui_theme.rgb 1 2 3);
  fg_case "a01" Tui_theme.transparent;
  fg_case "a02" { r = 300; g = -1; b = 16; a = 255 };
  fg_case "a03" { r = 10; g = 20; b = 30; a = 0 };
  line "reset" "a04" (esc Tui_theme.reset);
  let style_case label ?enabled ?fg ?bg ?bold ?dim ?italic ?underline text =
    line "style" label
      (esc (Tui_theme.style ?enabled ?fg ?bg ?bold ?dim ?italic ?underline text))
  in
  style_case "y00" "hi";
  style_case "y01" ~enabled:false ~bold:true "hi";
  style_case "y02" ~bold:true "";
  style_case "y03" ~bold:true "hi";
  style_case "y04" ~fg:(Tui_theme.rgb 1 2 3) "hi";
  style_case "y05" ~bg:(Tui_theme.rgb 4 5 6) "hi";
  style_case "y06" ~fg:(Tui_theme.rgb 1 2 3) ~bg:(Tui_theme.rgb 4 5 6) "hi";
  style_case "y07" ~bold:true ~dim:true ~italic:true ~underline:true
    ~fg:(Tui_theme.rgb 1 2 3) ~bg:(Tui_theme.rgb 4 5 6) "hi";
  style_case "y08" ~fg:Tui_theme.transparent "hi";
  style_case "y09" ~bg:Tui_theme.transparent ~bold:true "hi";
  style_case "y10" ~dim:true "x";
  style_case "y11" ~italic:true ~underline:true "x";
  style_case "y12" ~fg:{ r = 300; g = 0; b = 0; a = 255 } "x";
  style_case "y13" ~enabled:true "plain";
  style_case "y14" ~bold:false ~fg:(Tui_theme.rgb 9 9 9) "x";
  let oklch_case label c =
    let hue, chroma = Tui_theme.oklch_hue_chroma c in
    line "oklch" label
      (Printf.sprintf "%s|%.6f"
         (if chroma >= 0.01 then Printf.sprintf "%.6f" hue else "low")
         chroma)
  in
  oklch_case "o00" (Tui_theme.rgb 255 0 0);
  oklch_case "o01" (Tui_theme.rgb 0 255 0);
  oklch_case "o02" (Tui_theme.rgb 0 0 255);
  oklch_case "o03" (Tui_theme.rgb 255 255 0);
  oklch_case "o04" (Tui_theme.rgb 0 255 255);
  oklch_case "o05" (Tui_theme.rgb 255 0 255);
  oklch_case "o06" (Tui_theme.rgb 128 128 128);
  oklch_case "o07" (Tui_theme.rgb 255 255 255);
  oklch_case "o08" (Tui_theme.rgb 0 0 0);
  oklch_case "o09" (Tui_theme.of_hex "#3b7dd8");
  oklch_case "o10" (Tui_theme.of_hex "#fab283");
  oklch_case "o11" (Tui_theme.of_hex "#4fd6be");
  oklch_case "o12" (Tui_theme.hue_get dark.hue.blue 400);
  oklch_case "o13" (Tui_theme.hue_get dark.hue.orange 400);
  oklch_case "o14" (Tui_theme.hue_get light.hue.purple 400);
  oklch_case "o15" (Tui_theme.hue_get light.hue.green 400);
  oklch_case "o16" (Tui_theme.of_hex "#7699fe");
  oklch_case "o17" { r = 300; g = 10; b = 10; a = 255 };
  oklch_case "o18" { r = -10; g = 200; b = 100; a = 255 };
  oklch_case "o19" (Tui_theme.of_hex "#808080");
  let thue_case label theme target =
    line "thue" label (hex (Tui_theme.terminal_hue theme target))
  in
  thue_case "u00" dark 0.0;
  thue_case "u01" dark 30.0;
  thue_case "u02" dark 90.0;
  thue_case "u03" dark 180.0;
  thue_case "u04" dark 270.0;
  thue_case "u05" dark 359.0;
  thue_case "u06" light 0.0;
  thue_case "u07" light 120.0;
  thue_case "u08" light 240.0;
  thue_case "u09" light 300.0;
  thue_case "u10" dark (fst (Tui_theme.oklch_hue_chroma (Tui_theme.rgb 0 0 255)));
  thue_case "u11" dark (fst (Tui_theme.oklch_hue_chroma (Tui_theme.rgb 255 0 255)));
  thue_case "u12" light (fst (Tui_theme.oklch_hue_chroma (Tui_theme.rgb 0 0 255)));
  let pal_case label theme =
    let ansi, fg, bg = Tui_theme.terminal_palette theme in
    line "palette" label
      (String.concat "," (List.map hex ansi) ^ "|" ^ hex fg ^ "|" ^ hex bg)
  in
  pal_case "p00" dark;
  pal_case "p01" light;
  line "osc" "p02" (esc (Tui_theme.terminal_palette_osc dark));
  line "osc" "p03" (esc (Tui_theme.terminal_palette_osc light));
  ()
