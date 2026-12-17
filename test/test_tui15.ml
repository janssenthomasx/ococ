(* Batch22 tui15: shift+letter keybind matching, JS plugin dialog
   round-trip + slot text, diff base remote search, terminal
   palette mapping. *)

open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let write_file path text =
  let oc = open_out path in
  output_string oc text;
  close_out oc

let () = Unix.putenv "OPENCODE_PLUGIN_RUNTIME" "legacy" (* JS host coverage; product default is OCaml-only *)
let () =
  (* --- shift+letter: plain "G" matches shift+g (diff.last),
     "?" matches ?, shift+? and shift+/ (diff.help) --- *)
  let bindings = Tui_keybind.resolve (Json.Object []) in
  assert (Tui_keybind.matches bindings "diff.last" "G");
  assert (Tui_keybind.matches bindings "diff.last" "shift+g");
  assert (Tui_keybind.matches bindings "diff.last" "end");
  assert (not (Tui_keybind.matches bindings "diff.last" "g"));
  assert (Tui_keybind.matches bindings "diff.help" "?");
  assert (Tui_keybind.key_equal "shift+g" "G");
  assert (Tui_keybind.key_equal "G" "shift+g");
  assert (not (Tui_keybind.key_equal "g" "G"));
  (* config override written as plain uppercase also matches *)
  let overridden =
    Tui_keybind.resolve
      (Json.Object [ ("diff.last", Json.String "G") ])
  in
  assert (Tui_keybind.matches overridden "diff.last" "G");
  assert (Tui_keybind.matches overridden "diff.last" "shift+g");

  (* --- terminal palette: 16 colors, feedback/neutral mapping,
     SGR ansi codes recolored to truecolor --- *)
  let palette, fg, bg = Tui_theme.terminal_palette Tui_theme.default in
  assert (List.length palette = 16);
  assert (List.nth palette 1 = Tui_theme.default.text_feedback_error.base);
  assert (List.nth palette 2 = Tui_theme.default.text_feedback_success.base);
  assert (
    List.nth palette 0
    = Tui_theme.hue_get Tui_theme.default.hue.neutral 800);
  assert (
    List.nth palette 15
    = Tui_theme.hue_get Tui_theme.default.hue.neutral 100);
  assert (fg = Tui_theme.default.text_base);
  assert (bg = Tui_theme.default.background_raised_base);
  let vt = Tui_feature.vt_create ~cols:20 ~rows:2 in
  Tui_feature.vt_feed vt "\027[31mred\027[0m \027[42mgreen-bg\027[0m";
  let lines = Tui_feature.vt_styled_lines_palette palette fg bg vt in
  let joined = String.concat "\n" lines in
  let red = List.nth palette 1 and green = List.nth palette 2 in
  assert (
    contains joined
      (Printf.sprintf "38;2;%d;%d;%d" red.r red.g red.b));
  assert (
    contains joined
      (Printf.sprintf "48;2;%d;%d;%d" green.r green.g green.b));
  assert (not (contains joined "[0;31m"));
  (* 256-color and truecolor pass through *)
  let vt2 = Tui_feature.vt_create ~cols:20 ~rows:1 in
  Tui_feature.vt_feed vt2 "\027[38;5;200mx\027[38;2;1;2;3my";
  let joined2 =
    String.concat "\n"
      (Tui_feature.vt_styled_lines_palette palette fg bg vt2)
  in
  assert (contains joined2 "38;5;200");
  assert (contains joined2 "38;2;1;2;3");

  (* --- diff base search: substring, case-insensitive, limit
     after filter, symref excluded, committerdate order --- *)
  let dir = Filename.temp_file "tui15-repo" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let git args =
    let code, _, _ = Worktree.git_run ~cwd:dir args in
    assert (code = 0)
  in
  git [ "init"; "-q"; "-b"; "main" ];
  git [ "config"; "user.email"; "t@example.com" ];
  git [ "config"; "user.name"; "t" ];
  write_file (Filename.concat dir "a.txt") "a";
  git [ "add"; "." ];
  git [ "commit"; "-qm"; "one" ];
  git [ "branch"; "feature/alpha" ];
  git [ "branch"; "feature/beta" ];
  git [ "branch"; "hotfix" ];
  git [ "update-ref"; "refs/remotes/origin/feature/alpha" ; "HEAD" ];
  git [ "symbolic-ref"; "refs/remotes/origin/HEAD"; "refs/remotes/origin/feature/alpha" ];
  let all = Tui_data.diff_branches_search dir ~search:"" ~limit:100 in
  assert (List.mem "main" all);
  assert (List.mem "origin/feature/alpha" all);
  assert (not (List.mem "origin/HEAD" all));
  let feature =
    Tui_data.diff_branches_search dir ~search:" FEATURE " ~limit:100
  in
  assert (List.mem "feature/alpha" feature);
  assert (List.mem "feature/beta" feature);
  assert (not (List.mem "main" feature));
  let limited = Tui_data.diff_branches_search dir ~search:"feature" ~limit:1 in
  assert (List.length limited = 1);

  (* --- JS plugin dialog round-trip + slot text --- *)
  let plugin_dir = Filename.temp_file "tui15-plugin" "" in
  Sys.remove plugin_dir;
  Unix.mkdir plugin_dir 0o755;
  write_file
    (Filename.concat plugin_dir "index.mjs")
    {|export default {
  id: "test.dialog",
  setup(context) {
    context.ui.slot({ append: "sidebar.content", render: () => ({ type: "text", props: { children: "slot hello" } }) });
    context.keymap.layer(() => ({
      commands: [{
        id: "test.ask",
        title: "Ask",
        slash: { name: "ask" },
        run: async () => {
          const ok = await context.ui.dialog.confirm({ title: "Sure?", message: "really" });
          const name = await context.ui.dialog.prompt({ title: "Name", value: "bob" });
          const pick = await context.ui.dialog.select({
            title: "Pick",
            options: [{ title: "One", value: "one" }, { title: "Two", value: "two" }],
          });
          context.ui.toast.show({ message: `ok=${ok} name=${name} pick=${pick}` });
        },
      }],
    }));
  },
};
|};
  (match Tui_plugin_js.load plugin_dir with
   | Error message -> failwith ("plugin load: " ^ message)
   | Ok loaded ->
       assert (loaded.slots = [ "append:sidebar.content" ]);
       assert (
         loaded.slot_texts
         = [ ("append", "sidebar.content", "slot hello") ]);
       let seen = ref [] in
       let on_dialog (request : Tui_plugin_js.dialog_request) =
         seen := request.kind :: !seen;
         match request.kind with
         | "confirm" ->
             assert (request.title = "Sure?");
             Json.Bool true
         | "prompt" ->
             assert (request.value = Some "bob");
             Json.String "alice"
         | "select" ->
             assert (List.length request.options = 2);
             Json.Number "1"
         | _ -> Json.Null
       in
       (match
          Tui_plugin_js.dispatch ~on_dialog loaded ~id:"test.ask" ()
        with
        | Error message -> failwith ("dispatch: " ^ message)
        | Ok toasts ->
            assert (List.rev !seen = [ "confirm"; "prompt"; "select" ]);
            assert (
              List.exists
                (fun (t : Tui_plugin_js.toast) ->
                  t.message = "ok=true name=alice pick=two")
                toasts));
       Tui_plugin_js.deactivate loaded);
  print_endline "test_tui15 ok"
