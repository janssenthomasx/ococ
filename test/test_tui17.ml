(* Batch24 tui17: slot-tree resolver policy + JSX layout/style
   extraction, plugin dialog prompt/select/show + search/actions,
   keymap bind layer mode/priority/enabled/target/bindings,
   diff-base debounce/loading/error, terminal palette OSC. *)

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

let claim placement path text = { Tui_slot.placement; path; text }

let () = Unix.putenv "OPENCODE_PLUGIN_RUNTIME" "legacy" (* JS host coverage; product default is OCaml-only *)
let () =
  (* --- slot resolver (plugin/structure.ts) --- *)
  let paths =
    Tui_slot.mounted_paths ~home:false ~sidebar:true
  in
  assert (List.mem "session.panel" paths);
  assert (List.mem "sidebar.content" paths);
  let resolved =
    Tui_slot.resolve ~paths
      [
        claim "before" "prompt.footer" "BEFORE";
        claim "prepend" "prompt.footer" "PREPEND";
        claim "append" "prompt.footer" "APPEND";
        claim "after" "prompt.footer" "AFTER";
      ]
  in
  assert (
    Tui_slot.compose_lines resolved "prompt.footer" [ "HOST" ]
    = [ "BEFORE"; "PREPEND"; "HOST"; "APPEND"; "AFTER" ]);
  (* ancestor replace swallows descendant replace + inside claims,
     before/after on the boundary survive, last replace wins *)
  let resolved =
    Tui_slot.resolve ~paths
      [
        claim "replace" "prompt.footer.status" "INNER-REPLACE";
        claim "append" "prompt.footer.status" "INNER-APPEND";
        claim "replace" "prompt.footer" "FIRST";
        claim "replace" "prompt.footer" "TAKEOVER";
        claim "before" "prompt.footer" "BEFORE";
        claim "after" "prompt.footer" "AFTER";
        claim "prepend" "prompt.footer" "INSIDE";
      ]
  in
  assert (
    Tui_slot.compose_lines resolved "prompt.footer" [ "HOST" ]
    = [ "BEFORE"; "TAKEOVER"; "AFTER" ]);
  assert (List.length resolved.suppressed = 4);
  (* missing target: additive degrades to nearest ancestor,
     replace is suppressed, invalid path suppressed *)
  let resolved =
    Tui_slot.resolve ~paths
      [
        claim "append" "prompt.footer.missing" "DEGRADED";
        claim "replace" "prompt.footer.missing" "GONE";
        claim "append" "no.such.path" "ORPHAN";
        claim "append" ".bad" "INVALID";
      ]
  in
  assert (List.length resolved.degraded = 1);
  assert ((List.hd resolved.degraded).to_path = "prompt.footer");
  assert (
    Tui_slot.compose_lines resolved "prompt.footer" [ "HOST" ]
    = [ "HOST"; "DEGRADED" ]);
  assert (List.length resolved.suppressed = 3);

  (* --- terminal palette OSC (terminal-pane.tsx) --- *)
  let osc = Tui_theme.terminal_palette_osc Tui_theme.default in
  assert (contains osc "\027]4;0;#");
  assert (contains osc "\027]4;15;#");
  assert (contains osc "\027]10;#");
  assert (contains osc "\027]11;#");
  let vt = Tui_feature.vt_create ~cols:20 ~rows:2 in
  Tui_feature.vt_apply_theme_palette vt Tui_theme.default;
  Tui_feature.vt_feed vt "\027]4;1;?\027\\\027]10;?\027\\";
  let replies = Tui_feature.vt_drain_responses vt in
  let red =
    match Tui_feature.vt_palette vt with
    | Some (palette, _, _) -> List.nth palette 1
    | None -> assert false
  in
  assert (
    contains replies
      (Printf.sprintf "\027]4;1;rgb:%02x%02x/%02x%02x/%02x%02x" red.r
         red.r red.g red.g red.b red.b));
  assert (contains replies "\027]10;rgb:");
  (* child override + reset *)
  Tui_feature.vt_feed vt "\027]4;1;#010203\007\027]4;1;?\007";
  let replies = Tui_feature.vt_drain_responses vt in
  assert (contains replies "rgb:0101/0202/0303");
  Tui_feature.vt_feed vt "\027]104\007";
  assert (Tui_feature.vt_palette vt = None);
  (* RIS clears palette for checkpoint reapply *)
  Tui_feature.vt_apply_theme_palette vt Tui_theme.default;
  Tui_feature.vt_feed vt "\027c";
  assert (Tui_feature.vt_palette vt = None);

  (* --- diff base debounce/loading/error --- *)
  let session = Session.create_new ~title:"Diff" () in
  ignore
    (Session.add_message session
       (Message.User
          {
            base =
              { id = "msg_user"; metadata = None; time_created = 1_000L };
            text = "hi";
            files = None;
            agents = None;
            skills = None;
          }));
  let tui =
    Tui.create ~model:"mock-1" ~provider:"mock" ~model_label:"Mock"
      ~provider_label:"MockProv" ~directory:"/tmp/proj"
      ~color_enabled:false session
  in
  let searches = ref [] in
  let screens =
    {
      Tui_screens.default_data with
      diff_branches = [ "main" ];
      diff_base = Some "refs/heads/main";
      diff_branch_search =
        (fun query ->
          searches := query :: !searches;
          if query = "boom" then Error "git failed"
          else Ok [ "main"; "feature/x" ]);
    }
  in
  let state = Tui_app.create ~width:120 ~height:40 ~screens tui in
  let state = Tui_app.open_dialog state Tui_app.Diff_base in
  let dialog_of state =
    match state.Tui_app.dialog with
    | Some (_, dialog) -> dialog
    | None -> failwith "dialog closed"
  in
  (* initial resource load: loading empty view + footer *)
  let dialog = dialog_of state in
  assert (dialog.empty_view = Some "Loading branches…");
  assert (dialog.footer_text = Some "Remembered until the TUI exits");
  let state = Tui_app.tick ~now:(Unix.gettimeofday () +. 1.) state in
  let dialog = dialog_of state in
  assert (List.length dialog.options = 2);
  assert (dialog.selected = 0);
  assert ((List.hd dialog.options).current);
  (* typing debounces: no search until 150ms phase + load phase *)
  let state, _ =
    Tui_app.step_term_event state (`Key (`ASCII 'b', []))
  in
  assert (!searches = [ "" ]);
  let state = Tui_app.tick ~now:(Unix.gettimeofday () +. 0.1) state in
  assert (!searches = [ "" ]);
  let state = Tui_app.tick ~now:(Unix.gettimeofday () +. 1.) state in
  assert ((dialog_of state).empty_view = Some "Loading branches…");
  let state = Tui_app.tick ~now:(Unix.gettimeofday () +. 2.) state in
  assert (!searches = [ "b"; "" ]);
  assert (List.length (dialog_of state).options = 2);
  (* error empty view *)
  let state =
    {
      state with
      dialog =
        Some
          ( Tui_app.Diff_base,
            { (dialog_of state) with Tui_dialog.filter = "boom" } );
      diff_base_due = Some (0., "boom", true);
    }
  in
  let state = Tui_app.tick ~now:1. state in
  let dialog = dialog_of state in
  assert (
    dialog.empty_view
    = Some "Could not load branches. Reopen the picker to try again.");
  assert dialog.empty_error;

  (* --- plugin host: JSX layout/style, dialog, layer --- *)
  let plugin_dir = Filename.temp_file "tui17-plugin" "" in
  Sys.remove plugin_dir;
  Unix.mkdir plugin_dir 0o755;
  write_file
    (Filename.concat plugin_dir "index.mjs")
    {|export default {
  id: "test.tui17",
  setup(context) {
    context.ui.dialog.set({ size: "large", centered: true });
    context.ui.dialog.show(() => ({ type: "box", props: { children: [
      { type: "text", props: { children: "setup dialog" } },
    ] } }));
    context.ui.slot({ append: "sidebar.content", render: () => ({
      type: "box",
      props: { flexDirection: "row", gap: 2, paddingLeft: 1, children: [
        { type: "text", props: { fg: "#ff0000", bold: true, children: "RED" } },
        { type: "box", props: { children: [
          { type: "text", props: { children: "one" } },
          { type: "text", props: { fg: "blue", children: "two" } },
        ] } },
      ] },
    }) });
    context.ui.slot({ append: "sidebar.footer", render: () => "bare" });
    context.keymap.layer(() => ({
      mode: "modal",
      priority: 5,
      bindings: ["session.list"],
      commands: [
        { bind: "ctrl+shift+k", title: "Inline", run: () => context.ui.toast.show({ message: "inline" }) },
        { id: "test.off", bind: "ctrl+shift+o", enabled: false, run: () => {} },
        { id: "test.nobind", bind: false, palette: true, title: "NoBind", run: () => {} },
      ],
    }));
    context.keymap.layer(() => ({
      mode: "custom-mode",
      commands: [{ id: "test.custom", bind: "ctrl+shift+c", run: () => {} }],
    }));
    context.keymap.mode.push("custom-mode");
    context.keymap.layer(() => ({
      commands: [{
        id: "test.pick",
        title: "Pick",
        run: async () => {
          const pick = await context.ui.dialog.select({
            title: "Pick one",
            placeholder: "Filter things",
            current: "two",
            options: [
              { title: "One", value: "one", category: "A", footer: "f1" },
              { title: "Two", value: "two", category: "A", description: "second" },
              { title: "Three", value: "three", disabled: true },
            ],
            search: (query, options) => options.filter((o) => o.title.toLowerCase().includes(query)),
            actions: [
              { bind: "ctrl+f", title: "favorite", onTrigger: (value) => context.ui.toast.show({ message: "fav=" + value }) },
              { bind: "ctrl+n", title: "new", selection: "none", onTrigger: () => context.ui.toast.show({ message: "new" }) },
            ],
          });
          context.ui.toast.show({ message: "pick=" + pick });
        },
      }],
    }));
  },
};
|};
  (match Tui_plugin_js.load plugin_dir with
   | Error message -> failwith ("plugin load: " ^ message)
   | Ok loaded ->
       (* setup dialog queued with presentation, not answered *)
       assert (List.length loaded.pending_dialogs = 1);
       let seq, pending = List.hd loaded.pending_dialogs in
       assert (pending.kind = "show");
       assert (pending.size = "large" && pending.centered);
       assert (contains (Option.value pending.message ~default:"") "setup dialog");
       Tui_plugin_js.answer_pending_dialog loaded seq Json.Null;
       assert (loaded.pending_dialogs = []);
       (* JSX row layout + style, bare text crash suppressed *)
       let slot_text =
         List.find_map
           (fun (placement, path, text) ->
             if placement = "append" && path = "sidebar.content" then
               Some text
             else None)
           loaded.slot_texts
       in
       (match slot_text with
        | None -> failwith "slot text missing"
        | Some text ->
            assert (contains text "RED");
            assert (contains text "one");
            assert (contains text "two");
            assert (contains text "\027[38;2;255;0;0;1m");
            assert (contains text "\027[34m"));
       assert (
         not
           (List.exists
              (fun (_, path, _) -> path = "sidebar.footer")
              loaded.slot_texts));
       (* layer metadata *)
       let inline =
         List.find
           (fun (c : Tui_plugin_js.command) -> c.title = Some "Inline")
           loaded.commands
       in
       assert (inline.id = None && inline.layer_mode = "modal");
       assert (inline.layer_priority = 5);
       assert (loaded.bindings <> []);
       assert ((List.hd loaded.bindings).binding_id = "session.list");
       assert (List.mem "custom-mode" loaded.modes);
       (* select search + actions round-trip *)
       let on_dialog (request : Tui_plugin_js.dialog_request) =
         assert (request.kind = "select");
         assert (request.current_index = Some 1);
         assert (request.placeholder = Some "Filter things");
         assert (List.length request.actions = 2);
         (match request.search_fn with
          | Some search ->
              assert (search "tw" = Some [ 1 ]);
              assert (search "" = Some [ 0; 1 ])
          | None -> failwith "search missing");
         (match request.action_fn with
          | Some trigger -> trigger 0 (Some 1)
          | None -> failwith "action missing");
         Json.Number "1"
       in
       (match
          Tui_plugin_js.dispatch ~on_dialog loaded ~id:"test.pick" ()
        with
        | Error message -> failwith ("dispatch: " ^ message)
        | Ok toasts ->
            assert (
              List.exists
                (fun (t : Tui_plugin_js.toast) -> t.message = "pick=two")
                toasts);
            assert (
              List.exists
                (fun (t : Tui_plugin_js.toast) -> t.message = "fav=two")
                toasts));
       Tui_plugin_js.deactivate loaded);
  (* invalid slot claim + invalid layer command throw in setup *)
  let bad_dir = Filename.temp_file "tui17-bad" "" in
  Sys.remove bad_dir;
  Unix.mkdir bad_dir 0o755;
  write_file
    (Filename.concat bad_dir "index.mjs")
    {|export default { id: "bad", setup(context) {
  context.ui.slot({ append: "app", prepend: "app", render: () => null });
} };
|};
  (match Tui_plugin_js.load bad_dir with
   | Ok _ -> failwith "two placement keys should throw"
   | Error message ->
       assert (contains message "exactly one placement key"));
  print_endline "test_tui17 ok"
