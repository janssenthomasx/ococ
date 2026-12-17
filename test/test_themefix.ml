(* Regression: stale assertions cleared in gap28-themefix.
   - prompt metadata variant is feedback.warning BOLD (metadata.tsx
     TextAttributes.BOLD), emitted as one combined SGR segment since
     the ghost-band fix, so the sequence is ESC[1;38;2;245;167;66m.
   - a favorite free model heads the Favorites section and is removed
     from the listed Free group (dialog-model.tsx toOptions/listed),
     so the model dialog shows no "Free" category for it. *)

open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let models : Tui_dialog.model_entry list =
  [
    {
      provider_id = "opencode";
      provider_name = "OpenCode";
      model_id = "muse-ember-1.1-free";
      name = "Ember Free";
      favorite = true;
      free = true;
      detail_text = None;
      recent_rank = None;
      favorite_rank = None;
    };
    {
      provider_id = "anthropic";
      provider_name = "Anthropic";
      model_id = "claude-x";
      name = "Claude X";
      favorite = false;
      free = false;
      detail_text = None;
      recent_rank = None;
      favorite_rank = None;
    };
  ]

let () =
  let session = Session.create "ses_themefix" in
  let state =
    Tui.create ~agent:"build" ~model:"gpt-5" ~provider:"OpenAI"
      ~variant:"high" ~directory:"~/project" session
  in
  let colored = Tui.render ~width:80 ~height:24 state in
  assert (contains colored "\027[1;38;2;245;167;66m");
  let dialog =
    Tui_dialog.model_dialog ~theme:Tui_theme.default
      ~current:"anthropic/claude-x" models
  in
  let categories =
    List.filter_map (fun (item : Tui_dialog.item) -> item.category)
      dialog.options
  in
  assert (categories = [ "Favorites"; "Anthropic" ]);
  print_endline "test_themefix ok"
