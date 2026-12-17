open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let hex = Tui_theme.to_hex

let () =
  let dark = Tui_theme.opencode_dark in
  let light = Tui_theme.opencode_light in
  assert (dark.Tui_theme.name = "opencode");
  assert (Tui_theme.default = dark);
  (* Resolved base tokens, dark (assets/v2/opencode.json) *)
  assert (hex dark.text_base = "#ffffff");
  assert (hex dark.text_muted = "#808080");
  assert (hex dark.text_faint = "#808080");
  assert (hex dark.background_base = "#080808");
  assert (hex dark.background_raised_base = "#141414");
  assert (hex dark.background_raised_high = "#202020");
  assert (hex dark.background_raised_max = "#303030");
  assert (hex dark.border_base = "#484848");
  assert (hex dark.scrollbar_base = "#606060");
  assert (hex dark.text_feedback_warning.base = "#f5a742");
  assert (hex dark.text_feedback_error.base = "#ef6c6c");
  assert (hex dark.text_feedback_success.base = "#9ee77a");
  assert (hex dark.text_feedback_info.base = "#7699fe");
  assert (hex dark.text_action_primary.selected = "#fab283");
  assert (hex dark.text_action_secondary.focused = "#93a2b7");
  assert (hex dark.background_action_primary.focused = "#fab283");
  assert (Tui_theme.is_transparent dark.background_action_primary.base);
  assert (hex dark.syntax.keyword = "#9d7cd8");
  assert (hex dark.markdown.strong = "#f5a742");
  assert (hex dark.diff.text_added = "#4fd6be");
  assert (List.length dark.categorical = 5);
  assert (hex (Tui_theme.hue_get (List.nth dark.categorical 1) 400) = "#a383e2");
  (* Light overrides *)
  assert (hex light.text_base = "#101010");
  assert (hex light.text_muted = "#808080");
  assert (hex light.background_base = "#ffffff");
  assert (hex light.background_raised_base = "#f2f2f2");
  assert (hex light.border_base = "#b8b8b8");
  assert (hex light.scrollbar_base = "#a0a0a0");
  assert (hex light.text_feedback_warning.base = "#d68c27");
  assert (hex light.text_feedback_error.base = "#ec6262");
  assert (hex light.syntax.keyword = "#d68c27");
  assert (hex light.markdown.text = "#1a1a1a");
  assert (hex light.diff.text_added = "#1e725c");
  assert (hex light.dialog_background_base = "#fafafa");
  assert (hex dark.dialog_background_base = "#141414");
  assert (hex dark.dialog_footer_text_muted = "#b0b0b0");
  (* Hex parsing shapes from the theme schema *)
  assert (hex (Tui_theme.of_hex "#abc") = "#aabbcc");
  assert (hex (Tui_theme.of_hex "#AABBCC") = "#aabbcc");
  assert (Tui_theme.is_transparent (Tui_theme.of_hex "transparent"));
  (* tint and hue step decrease, as in theme/color.ts and resolve.ts *)
  assert (hex (Tui_theme.tint dark.background_base dark.text_base 0.25) = "#464646");
  assert (hex (Tui_theme.decrease dark dark.background_raised_base 1) = "#202020");
  assert (hex (Tui_theme.increase dark dark.background_raised_base 1) = "#101010");
  (* ANSI styling, and color off passes through *)
  let styled = Tui_theme.style ~fg:dark.text_muted "muted" in
  assert (contains styled "\027[38;2;128;128;128m");
  assert (contains styled "muted\027[0m");
  assert (Tui_theme.style ~enabled:false ~fg:dark.text_muted "muted" = "muted");
  (* Render integration: colored by default, plain when color off *)
  let session = Session.create "ses_theme" in
  let state =
    Tui.create ~agent:"build" ~model:"gpt-5" ~provider:"OpenAI"
      ~variant:"high" ~directory:"~/project" session
  in
  let colored = Tui.render ~width:80 ~height:24 state in
  assert (contains colored "\027[38;2;128;128;128m");
  assert (contains colored "\027[38;2;255;255;255m");
  (* variant label: feedback.warning bold (metadata.tsx), one combined
     SGR segment since the ghost-band fix *)
  assert (contains colored "\027[1;38;2;245;167;66m");
  assert (contains colored "\027[48;2;32;32;32m");
  assert (contains colored "Ask anything…");
  let plain = Tui.render ~color:false ~width:80 ~height:24 state in
  assert (not (contains plain "\027["));
  assert (contains plain "Build · gpt-5 OpenAI · high");
  let light_state =
    Tui.create ~theme:Tui_theme.opencode_light ~directory:"~/project" session
  in
  let light_view = Tui.render ~width:80 ~height:24 light_state in
  assert (contains light_view "\027[38;2;16;16;16m");
  print_endline "test_tui_theme ok"
