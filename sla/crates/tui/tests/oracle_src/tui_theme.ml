(* Verbatim copy of lib/tui_theme.ml. *)
(* TUI theme mirroring opencode's built-in "opencode" theme.
   Evidence: packages/tui/src/theme/assets/v2/opencode.json (base/light/dark),
   packages/tui/src/theme/index.ts (default theme "opencode"),
   packages/tui/src/context/theme.tsx (initial mode dark, active "opencode"),
   packages/theme/src/tui/{types,schema,expand,resolve}.ts (token semantics
   and defaults), packages/tui/src/theme/color.ts (tint).
   Values below are the resolved tokens: base merged with the mode's hue
   scales and mode overrides, $references expanded, expand.ts defaults
   applied (faint = muted, selection, feedback muted, state fallbacks). *)

type mode = Light | Dark

let mode_to_string = function Light -> "light" | Dark -> "dark"

let mode_of_string = function
  | "light" -> Some Light
  | "dark" -> Some Dark
  | _ -> None

(* RGBA as in @opentui/core; alpha 0 is "transparent". *)
type color = { r : int; g : int; b : int; a : int }

let clamp_channel v = max 0 (min 255 v)

let rgb r g b =
  { r = clamp_channel r; g = clamp_channel g; b = clamp_channel b; a = 255 }

let transparent = { r = 0; g = 0; b = 0; a = 0 }

let is_transparent c = c.a = 0

let hex_digit c =
  match c with
  | '0' .. '9' -> Char.code c - Char.code '0'
  | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
  | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
  | _ -> invalid_arg "Tui_theme.of_hex"

(* Schema HexColor: #rgb, #rgba, #rrggbb or #rrggbbaa. *)
let of_hex s =
  if s = "transparent" then transparent
  else if String.length s < 2 || s.[0] <> '#' then
    invalid_arg ("Tui_theme.of_hex: " ^ s)
  else
    let digits = String.sub s 1 (String.length s - 1) in
    let pair i = (hex_digit digits.[i] * 16) + hex_digit digits.[i + 1] in
    let single i = hex_digit digits.[i] * 17 in
    match String.length digits with
    | 3 -> rgb (single 0) (single 1) (single 2)
    | 4 -> { (rgb (single 0) (single 1) (single 2)) with a = single 3 }
    | 6 -> rgb (pair 0) (pair 2) (pair 4)
    | 8 -> { (rgb (pair 0) (pair 2) (pair 4)) with a = pair 6 }
    | _ -> invalid_arg ("Tui_theme.of_hex: " ^ s)

let to_hex c =
  if c.a = 255 then
    Printf.sprintf "#%02x%02x%02x" (clamp_channel c.r) (clamp_channel c.g)
      (clamp_channel c.b)
  else
    Printf.sprintf "#%02x%02x%02x%02x" (clamp_channel c.r)
      (clamp_channel c.g) (clamp_channel c.b) (clamp_channel c.a)

(* theme/color.ts tint: overlay blended over base by alpha. *)
let tint base overlay alpha =
  (* alpha outside 0..1 (or NaN) extrapolated channels past
     0..255 and crashed notty rgb_888; opentui RGBA clamps *)
  let alpha =
    if Float.is_nan alpha then 0. else max 0. (min 1. alpha)
  in
  let mix x y =
    clamp_channel
      (int_of_float
         (Float.round
            (float_of_int (clamp_channel x)
            +. ((float_of_int (clamp_channel y)
                 -. float_of_int (clamp_channel x))
               *. alpha))))
  in
  rgb (mix base.r overlay.r) (mix base.g overlay.g) (mix base.b overlay.b)

(* --- token shapes (packages/theme/src/tui/types.ts) --- *)

type stateful = {
  base : color;
  hovered : color;
  focused : color;
  pressed : color;
  selected : color;
  disabled : color;
}

type action_state = Base | Hovered | Focused | Pressed | Selected | Disabled

let stateful_get s = function
  | Base -> s.base
  | Hovered -> s.hovered
  | Focused -> s.focused
  | Pressed -> s.pressed
  | Selected -> s.selected
  | Disabled -> s.disabled

(* expand.ts: unset states fall back to base. *)
let stateful ?hovered ?focused ?pressed ?selected ?disabled base =
  {
    base;
    hovered = Option.value hovered ~default:base;
    focused = Option.value focused ~default:base;
    pressed = Option.value pressed ~default:base;
    selected = Option.value selected ~default:base;
    disabled = Option.value disabled ~default:base;
  }

type feedback = { base : color; muted : color }

type diff = {
  text_added : color;
  text_removed : color;
  text_context : color;
  text_hunk_header : color;
  background_added : color;
  background_removed : color;
  background_context : color;
  highlight_added : color;
  highlight_removed : color;
  line_number_text : color;
  line_number_background_added : color;
  line_number_background_removed : color;
}

type syntax = {
  comment : color;
  keyword : color;
  function_ : color;
  variable : color;
  string_ : color;
  number : color;
  type_ : color;
  operator : color;
  punctuation : color;
}

type markdown = {
  text : color;
  heading : color;
  link : color;
  link_text : color;
  code : color;
  block_quote : color;
  emphasis : color;
  strong : color;
  horizontal_rule : color;
  list_item : color;
  list_enumeration : color;
  image : color;
  image_text : color;
  code_block : color;
}

(* Hue scales keyed by step 100..900 (schema HueStep). *)
type hue_scale = (int * color) list

let hue_get scale step = List.assoc step scale

type hue = {
  gray : hue_scale;
  blue : hue_scale;
  orange : hue_scale;
  purple : hue_scale;
  red : hue_scale;
  green : hue_scale;
  (* semantic aliases in the theme document *)
  accent : hue_scale;
  interactive : hue_scale;
  neutral : hue_scale;
}

type t = {
  name : string;
  mode : mode;
  hue : hue;
  categorical : hue_scale list;
  text_base : color;
  text_muted : color;
  text_faint : color;
  text_selection : color;
  text_action_primary : stateful;
  text_action_secondary : stateful;
  text_action_destructive : stateful;
  text_formfield : stateful;
  text_feedback_error : feedback;
  text_feedback_warning : feedback;
  text_feedback_success : feedback;
  text_feedback_info : feedback;
  background_base : color;
  background_selection : color;
  background_raised_base : color;
  background_raised_high : color;
  background_raised_max : color;
  background_action_primary : stateful;
  background_action_secondary : stateful;
  background_action_destructive : stateful;
  background_formfield : stateful;
  background_feedback_error : color;
  background_feedback_warning : color;
  background_feedback_success : color;
  background_feedback_info : color;
  border_base : color;
  scrollbar_base : color;
  diff : diff;
  find_text_current : color;
  find_background_match : color;
  find_background_current : color;
  syntax : syntax;
  markdown : markdown;
  dialog_background_base : color;
  dialog_background_raised_high : color;
  dialog_action_hovered : color;
  dialog_footer_text_muted : color;
}

let scale hexes =
  List.map2 (fun step hex -> (step, of_hex hex))
    [ 100; 200; 300; 400; 500; 600; 700; 800; 900 ]
    hexes

(* assets/v2/opencode.json light.hue / dark.hue, verbatim. *)
let light_hue =
  let gray = scale [ "#101010"; "#505050"; "#808080"; "#b5b5b5"; "#e6e6e6"; "#eeeeee"; "#f2f2f2"; "#fafafa"; "#ffffff" ] in
  let blue = scale [ "#1b1f2e"; "#6e7380"; "#9ba1b2"; "#6c8ffe"; "#b9c9f5"; "#d3ddf8"; "#eaf0ff"; "#f4f7ff"; "#fbfcff" ] in
  {
    gray;
    blue;
    orange = scale [ "#2e241b"; "#7d7670"; "#afa49d"; "#c4713a"; "#e8c7ad"; "#f0dcce"; "#fcf2ea"; "#fdf8f4"; "#fefdfb" ];
    purple = scale [ "#231b2e"; "#74707c"; "#a29dae"; "#9d78df"; "#cdbee7"; "#e8e0f8"; "#f0ebfa"; "#f8f5fc"; "#fcfbfe" ];
    red = scale [ "#2e1b1b"; "#7e6d6d"; "#b09999"; "#ec6262"; "#eab8b8"; "#fbdada"; "#fdeaea"; "#fff6f6"; "#fffbfb" ];
    green = scale [ "#1b2e1b"; "#6d7e6d"; "#99b099"; "#62ec62"; "#b8eab8"; "#dafbda"; "#eafdea"; "#f6fff6"; "#fbfffb" ];
    accent = blue;
    interactive = blue;
    neutral = gray;
  }

let dark_hue =
  let gray = scale [ "#ffffff"; "#b0b0b0"; "#808080"; "#444444"; "#303030"; "#202020"; "#141414"; "#101010"; "#080808" ] in
  let blue = scale [ "#f1f4ff"; "#93a2b7"; "#6d7a8d"; "#7699fe"; "#426097"; "#23344b"; "#162333"; "#0d1621"; "#050a12" ] in
  {
    gray;
    blue;
    orange = scale [ "#f6f0eb"; "#b09c8d"; "#807770"; "#ecb081"; "#896b50"; "#42372c"; "#2c241d"; "#1b1612"; "#0d0907" ];
    purple = scale [ "#f7f2ff"; "#af9eba"; "#7d7492"; "#a383e2"; "#685588"; "#3b3347"; "#241e2c"; "#130f18"; "#0c080e" ];
    red = scale [ "#fff2f2"; "#b09492"; "#90706f"; "#ef6c6c"; "#90494a"; "#4a2e2e"; "#2e1f1f"; "#1a1313"; "#0d0909" ];
    green = scale [ "#f1f1f1"; "#c5cfc5"; "#8f9c8f"; "#9ee77a"; "#499049"; "#2c422c"; "#1f2e1f"; "#131a13"; "#090d09" ];
    accent = blue;
    interactive = blue;
    neutral = gray;
  }

let dark_diff background_context =
  {
    text_added = of_hex "#4fd6be";
    text_removed = of_hex "#c53b53";
    text_context = of_hex "#828bb8";
    text_hunk_header = of_hex "#828bb8";
    background_added = of_hex "#20303b";
    background_removed = of_hex "#37222c";
    background_context;
    highlight_added = of_hex "#b8db87";
    highlight_removed = of_hex "#e26a75";
    line_number_text = of_hex "#8f8f8f";
    line_number_background_added = of_hex "#1b2b34";
    line_number_background_removed = of_hex "#2d1f26";
  }

let light_diff background_context =
  {
    text_added = of_hex "#1e725c";
    text_removed = of_hex "#c53b53";
    text_context = of_hex "#7086b5";
    text_hunk_header = of_hex "#7086b5";
    background_added = of_hex "#d5e5d5";
    background_removed = of_hex "#f7d8db";
    background_context;
    highlight_added = of_hex "#4db380";
    highlight_removed = of_hex "#f52a65";
    line_number_text = of_hex "#595959";
    line_number_background_added = of_hex "#c5d5c5";
    line_number_background_removed = of_hex "#e7c8cb";
  }

let dark_syntax =
  {
    comment = of_hex "#808080";
    keyword = of_hex "#9d7cd8";
    function_ = of_hex "#fab283";
    variable = of_hex "#e06c75";
    string_ = of_hex "#7fd88f";
    number = of_hex "#f5a742";
    type_ = of_hex "#e5c07b";
    operator = of_hex "#56b6c2";
    punctuation = of_hex "#eeeeee";
  }

let light_syntax =
  {
    comment = of_hex "#8a8a8a";
    keyword = of_hex "#d68c27";
    function_ = of_hex "#3b7dd8";
    variable = of_hex "#d1383d";
    string_ = of_hex "#3d9a57";
    number = of_hex "#d68c27";
    type_ = of_hex "#b0851f";
    operator = of_hex "#318795";
    punctuation = of_hex "#1a1a1a";
  }

let dark_markdown =
  {
    text = of_hex "#eeeeee";
    heading = of_hex "#9d7cd8";
    link = of_hex "#fab283";
    link_text = of_hex "#56b6c2";
    code = of_hex "#7fd88f";
    block_quote = of_hex "#e5c07b";
    emphasis = of_hex "#e5c07b";
    strong = of_hex "#f5a742";
    horizontal_rule = of_hex "#808080";
    list_item = of_hex "#fab283";
    list_enumeration = of_hex "#56b6c2";
    image = of_hex "#fab283";
    image_text = of_hex "#56b6c2";
    code_block = of_hex "#eeeeee";
  }

let light_markdown =
  {
    text = of_hex "#1a1a1a";
    heading = of_hex "#d68c27";
    link = of_hex "#3b7dd8";
    link_text = of_hex "#318795";
    code = of_hex "#3d9a57";
    block_quote = of_hex "#b0851f";
    emphasis = of_hex "#b0851f";
    strong = of_hex "#d68c27";
    horizontal_rule = of_hex "#8a8a8a";
    list_item = of_hex "#3b7dd8";
    list_enumeration = of_hex "#318795";
    image = of_hex "#3b7dd8";
    image_text = of_hex "#318795";
    code_block = of_hex "#1a1a1a";
  }

(* Resolve the built-in "opencode" theme for a mode: base tokens with
   $hue/$text/$background references expanded against the mode's hues,
   then light overrides where the document defines them. *)
let opencode mode =
  let hue = match mode with Light -> light_hue | Dark -> dark_hue in
  let neutral step = hue_get hue.neutral step in
  let interactive step = hue_get hue.interactive step in
  let text_base = neutral 100 in
  let text_muted = neutral 300 in
  let background_base = neutral 900 in
  let raised_base = neutral 700 in
  let raised_high = neutral 600 in
  let raised_max = neutral 500 in
  (* v2.5.1 default theme action primary is the classic primary:
     dark #fab283 (orange) with #0a0a0a text on it, light #3b7dd8
     with white text -- the /model dialog selection highlight.
     The newer blue interactive scale is not the shipped default. *)
  let primary =
    of_hex (match mode with Dark -> "#fab283" | Light -> "#3b7dd8")
  in
  let on_primary =
    of_hex (match mode with Dark -> "#0a0a0a" | Light -> "#ffffff")
  in
  let text_action_primary =
    stateful ~focused:on_primary ~selected:primary ~disabled:text_muted
      text_base
  in
  let background_action_primary =
    stateful ~hovered:raised_base ~focused:primary ~selected:transparent
      transparent
  in
  let feedback base = { base; muted = base } in
  {
    name = "opencode";
    mode;
    hue;
    (* base.categorical: blue, purple, green, orange, red *)
    categorical = [ hue.blue; hue.purple; hue.green; hue.orange; hue.red ];
    text_base;
    text_muted;
    text_faint = text_muted;
    text_selection = text_action_primary.focused;
    text_action_primary;
    text_action_secondary =
      stateful ~hovered:text_base ~focused:(interactive 200) text_muted;
    text_action_destructive =
      stateful ~disabled:text_muted (neutral 900);
    text_formfield =
      stateful ~hovered:primary ~focused:primary ~pressed:primary
        ~selected:primary ~disabled:text_muted text_base;
    text_feedback_error = feedback (hue_get hue.red 400);
    text_feedback_warning =
      feedback (of_hex (match mode with Dark -> "#f5a742" | Light -> "#d68c27"));
    text_feedback_success = feedback (hue_get hue.green 400);
    text_feedback_info = feedback (hue_get hue.blue 400);
    background_base;
    background_selection = background_action_primary.focused;
    background_raised_base = raised_base;
    background_raised_high = raised_high;
    background_raised_max = raised_max;
    background_action_primary;
    background_action_secondary = stateful transparent;
    background_action_destructive = stateful (hue_get hue.red 400);
    background_formfield = stateful background_base;
    background_feedback_error = background_base;
    background_feedback_warning = background_base;
    background_feedback_success = background_base;
    background_feedback_info = background_base;
    border_base =
      of_hex (match mode with Dark -> "#484848" | Light -> "#b8b8b8");
    scrollbar_base =
      of_hex (match mode with Dark -> "#606060" | Light -> "#a0a0a0");
    diff =
      (match mode with
       | Dark -> dark_diff raised_base
       | Light -> light_diff raised_base);
    (* resolve.ts find defaults *)
    find_text_current = text_action_primary.focused;
    find_background_match = raised_max;
    find_background_current = background_action_primary.focused;
    syntax = (match mode with Dark -> dark_syntax | Light -> light_syntax);
    markdown =
      (match mode with Dark -> dark_markdown | Light -> light_markdown);
    (* base.@dialog, with light overrides *)
    dialog_background_base =
      (match mode with Dark -> raised_base | Light -> neutral 800);
    dialog_background_raised_high =
      (match mode with Dark -> raised_high | Light -> neutral 700);
    dialog_action_hovered =
      (match mode with Dark -> raised_max | Light -> neutral 600);
    dialog_footer_text_muted = neutral 200;
  }

let opencode_dark = opencode Dark

let opencode_light = opencode Light

(* context/theme.tsx initial store: mode dark, active "opencode". *)
let default = opencode_dark

(* resolve.ts increase/decrease: shift a hue-sourced color along its
   scale by whole steps, clamped; non-hue colors pass through. *)
let shift theme color amount =
  let scales =
    [
      theme.hue.gray; theme.hue.blue; theme.hue.orange; theme.hue.purple;
      theme.hue.red; theme.hue.green;
    ]
  in
  let steps = [ 100; 200; 300; 400; 500; 600; 700; 800; 900 ] in
  let rec find = function
    | [] -> color
    | scale :: rest -> (
        match
          List.fold_left
            (fun acc (index, (_, c)) ->
              match acc with Some _ -> acc | None -> if c = color then Some index else None)
            None
            (List.mapi (fun index item -> (index, item)) scale)
        with
        | None -> find rest
        | Some index ->
            let clamped =
              max 0 (min (List.length steps - 1) (index + amount))
            in
            hue_get scale (List.nth steps clamped))
  in
  find scales

let increase theme color amount = shift theme color amount

let decrease theme color amount = shift theme color (-amount)

(* --- ANSI rendering --- *)

let reset = "\027[0m"

let fg_code c =
  if is_transparent c then ""
  else
    Printf.sprintf "\027[38;2;%d;%d;%dm" (clamp_channel c.r)
      (clamp_channel c.g) (clamp_channel c.b)

let bg_code c =
  if is_transparent c then ""
  else
    Printf.sprintf "\027[48;2;%d;%d;%dm" (clamp_channel c.r)
      (clamp_channel c.g) (clamp_channel c.b)

(* Truecolor SGR styling; disabled or empty text passes through plain,
   so pure rendering stays testable with color off. One combined SGR
   sequence per styled segment: render lines nest segments (an outer
   bg wrap around inner fg segments), and the notty adapter's
   reset-stack can only restore the outer attribute after an inner
   reset when each segment opens with exactly one sequence. Separate
   bold/fg/bg sequences made adjacent segments indistinguishable
   from one segment, so the second reset cleared to the terminal
   default background -- the dark ghost bands trailing the logo and
   prompt rows on terminals whose default bg differs from the
   theme background.base. *)
let style ?(enabled = true) ?fg ?bg ?(bold = false) ?(dim = false)
    ?(italic = false) ?(underline = false) text =
  if (not enabled) || text = "" then text
  else
    let params =
      (if bold then [ "1" ] else [])
      @ (if dim then [ "2" ] else [])
      @ (if italic then [ "3" ] else [])
      @ (if underline then [ "4" ] else [])
      @ (match fg with
         | Some c when not (is_transparent c) ->
             [
               Printf.sprintf "38;2;%d;%d;%d" (clamp_channel c.r)
                 (clamp_channel c.g) (clamp_channel c.b);
             ]
         | _ -> [])
      @
      match bg with
      | Some c when not (is_transparent c) ->
          [
            Printf.sprintf "48;2;%d;%d;%d" (clamp_channel c.r)
              (clamp_channel c.g) (clamp_channel c.b);
          ]
      | _ -> []
    in
    match params with
    | [] -> text
    | _ -> "\027[" ^ String.concat ";" params ^ "m" ^ text ^ reset

(* --- terminal pane palette (component/terminal-pane.tsx
   terminalPalette): the 16 ANSI colors the embedded terminal
   renders with, derived from the theme tokens; OSC 4/10/11 in
   the original, SGR truecolor mapping here. --- *)

(* rgbToOklch hue/chroma (theme package oklch conversion). *)
let oklch_hue_chroma (c : color) =
  let lin v =
    let v = float_of_int v /. 255. in
    if v <= 0.04045 then v /. 12.92 else ((v +. 0.055) /. 1.055) ** 2.4
  in
  let r = lin c.r and g = lin c.g and b = lin c.b in
  let l = (0.4122214708 *. r) +. (0.5363325363 *. g) +. (0.0514459929 *. b) in
  let m = (0.2119034982 *. r) +. (0.6806995451 *. g) +. (0.1073969566 *. b) in
  let s = (0.0883024619 *. r) +. (0.2817188376 *. g) +. (0.6299787005 *. b) in
  let cbrt x = if x >= 0. then x ** (1. /. 3.) else -.((-.x) ** (1. /. 3.)) in
  let l' = cbrt l and m' = cbrt m and s' = cbrt s in
  let a =
    (1.9779984951 *. l') -. (2.4285922050 *. m') +. (0.4505937099 *. s')
  in
  let b_ =
    (0.0259040371 *. l') +. (0.7827717662 *. m') -. (0.8086757660 *. s')
  in
  let chroma = sqrt ((a *. a) +. (b_ *. b_)) in
  let hue = atan2 b_ a *. 180. /. Float.pi in
  ((if hue < 0. then hue +. 360. else hue), chroma)

let terminal_hue theme target =
  let scales =
    [
      theme.hue.gray; theme.hue.blue; theme.hue.orange; theme.hue.purple;
      theme.hue.red; theme.hue.green; theme.hue.accent;
      theme.hue.interactive; theme.hue.neutral;
    ]
  in
  let nearest =
    List.fold_left
      (fun best scale ->
        let color = hue_get scale 400 in
        let hue, chroma = oklch_hue_chroma color in
        if color.a = 0 || chroma < 0.03 then best
        else
          let distance =
            let d = abs_float (hue -. target) in
            min d (360. -. d)
          in
          match best with
          | Some (_, best_distance) when best_distance <= distance -> best
          | _ -> Some (color, distance))
      None scales
  in
  match nearest with
  | Some (color, distance) when distance <= 30. -> color
  | _ -> hue_get theme.hue.accent 400

(* Returns (ansi16, foreground, background). *)
let terminal_palette theme =
  let dark = theme.mode = Dark in
  let black = hue_get theme.hue.neutral (if dark then 800 else 200) in
  let white = hue_get theme.hue.neutral (if dark then 200 else 800) in
  let bright_white = hue_get theme.hue.neutral (if dark then 100 else 900) in
  let blue = terminal_hue theme (fst (oklch_hue_chroma (rgb 0 0 255))) in
  let magenta =
    terminal_hue theme (fst (oklch_hue_chroma (rgb 255 0 255)))
  in
  let normal =
    [
      theme.text_feedback_error.base;
      theme.text_feedback_success.base;
      theme.text_feedback_warning.base;
      blue;
      magenta;
      theme.text_feedback_info.base;
      white;
    ]
  in
  let bright =
    List.map (fun color -> decrease theme color 1)
      (List.filteri (fun i _ -> i < 6) normal)
  in
  ( [ black ] @ normal @ [ theme.text_muted ] @ bright @ [ bright_white ],
    theme.text_base,
    theme.background_raised_base )

(* terminal-pane.tsx terminalPalette: OSC 4 for ansi 0-15, OSC 10
   foreground, OSC 11 background, ST-terminated, written into the
   embedded terminal on mount/theme change/checkpoint restore *)
let terminal_palette_osc theme =
  let palette, fg, bg = terminal_palette theme in
  let hex color = to_hex { color with a = 255 } in
  String.concat ""
    (List.mapi
       (fun index color ->
         Printf.sprintf "\027]4;%d;%s\027\\" index (hex color))
       palette
    @ [
        Printf.sprintf "\027]10;%s\027\\" (hex fg);
        Printf.sprintf "\027]11;%s\027\\" (hex bg);
      ])
