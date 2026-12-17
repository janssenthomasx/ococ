(* Batch24 tui17: slot-tree resolver policy, OCaml plugin slot
   texts, plugin dialog prompt/select/show + search/actions,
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

let () = Unix.putenv "OPENCODE_PLUGIN_RUNTIME" "ocaml" (* OCaml TUI plugins only; no JS host *)

(* Compile an OCaml TUI plugin fixture (NDJSON protocol, see
   docs/PLUGIN-OCAML.md) into [dir]/tui, as a plugin author
   would; JS TUI plugins are no longer supported. *)
let compile_tui_plugin dir source =
  let rec find_repo path depth =
    if Sys.file_exists (Filename.concat path "lib/json.ml") then path
    else if depth = 0 then failwith "repo root not found"
    else find_repo (Filename.dirname path) (depth - 1)
  in
  let repo = find_repo (Sys.getcwd ()) 6 in
  let oc = open_out (Filename.concat dir "fixture.ml") in
  output_string oc source;
  close_out oc;
  let command =
    Printf.sprintf
      "cp %s %s && cd %s && ocamlopt -thread -o tui unix.cmxa threads.cmxa json.ml fixture.ml"
      (Filename.quote (Filename.concat repo "lib/json.ml"))
      (Filename.quote dir) (Filename.quote dir)
  in
  if Sys.command command <> 0 then failwith "compile tui plugin fixture"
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

  (* --- OCaml plugin: slot texts, dialog, layer --- *)
  let plugin_dir = Filename.temp_file "tui17-plugin" "" in
  Sys.remove plugin_dir;
  Unix.mkdir plugin_dir 0o755;
  compile_tui_plugin plugin_dir {|
let emit json =
  print_string (Json.to_string json ^ "\n");
  flush stdout

let field name = function
  | Json.Object fields -> List.assoc_opt name fields
  | _ -> None

let str_field name json =
  match field name json with Some (Json.String s) -> s | _ -> ""

let read_json () =
  match Json.parse (input_line stdin) with
  | Ok json -> json
  | Error _ -> Json.Null

let toast message = Json.Object [ ("message", Json.String message) ]

let command fields = Json.Object fields

let () =
  if Sys.getenv_opt "TUI17_BAD" = Some "1" then begin
    emit
      (Json.Object
         [
           ("type", Json.String "error");
           ( "message",
             Json.String "Slot claim requires exactly one placement key" );
         ]);
    exit 1
  end;
  emit
    (Json.Object
       [
         ("type", Json.String "dialog_set");
         ("size", Json.String "large");
         ("centered", Json.Bool true);
       ]);
  emit
    (Json.Object
       [
         ("type", Json.String "dialog");
         ("seq", Json.Number "1");
         ("kind", Json.String "show");
         ("title", Json.String "");
         ("message", Json.String "setup dialog");
       ]);
  emit
    (Json.Object
       [
         ("type", Json.String "ready");
         ("id", Json.String "test.tui17");
         ( "commands",
           Json.Array
             [
               command
                 [
                   ("key", Json.String "Inline");
                   ("id", Json.Null);
                   ("title", Json.String "Inline");
                   ("bind", Json.String "ctrl+shift+k");
                   ("mode", Json.String "modal");
                   ("priority", Json.Number "5");
                   ("layerEnabled", Json.Bool true);
                 ];
               command
                 [
                   ("key", Json.String "test.off");
                   ("id", Json.String "test.off");
                   ("bind", Json.String "ctrl+shift+o");
                   ("enabled", Json.Bool false);
                   ("mode", Json.String "modal");
                   ("priority", Json.Number "5");
                 ];
               command
                 [
                   ("key", Json.String "test.nobind");
                   ("id", Json.String "test.nobind");
                   ("bindDisabled", Json.Bool true);
                   ("palette", Json.Bool true);
                   ("title", Json.String "NoBind");
                   ("mode", Json.String "modal");
                   ("priority", Json.Number "5");
                 ];
               command
                 [
                   ("key", Json.String "test.custom");
                   ("id", Json.String "test.custom");
                   ("bind", Json.String "ctrl+shift+c");
                   ("mode", Json.String "custom-mode");
                 ];
               command
                 [
                   ("key", Json.String "test.pick");
                   ("id", Json.String "test.pick");
                   ("title", Json.String "Pick");
                 ];
             ] );
         ( "bindings",
           Json.Array
             [
               Json.Object
                 [
                   ("id", Json.String "session.list");
                   ("mode", Json.String "modal");
                   ("priority", Json.Number "5");
                   ("enabled", Json.Bool true);
                   ("targetActive", Json.Bool true);
                 ];
             ] );
         ("modes", Json.Array [ Json.String "custom-mode" ]);
         ("toasts", Json.Array []);
         ( "slots",
           Json.Array
             [
               Json.String "append:sidebar.content";
               Json.String "append:sidebar.footer";
             ] );
         ( "slotTexts",
           Json.Array
             [
               Json.Object
                 [
                   ("placement", Json.String "append");
                   ("path", Json.String "sidebar.content");
                   ( "text",
                     Json.String
                       " \027[38;2;255;0;0;1mRED\027[0m  one\n     \027[34mtwo\027[0m" );
                 ];
             ] );
         ("pages", Json.Array []);
       ]);
  let values = [| "one"; "two"; "three" |] in
  let titles = [ "One"; "Two" ] in
  let rec loop () =
    let msg = read_json () in
    match str_field "type" msg with
    | "dispatch" ->
        emit
          (Json.Object
             [
               ("type", Json.String "dialog");
               ("seq", Json.Number "2");
               ("kind", Json.String "select");
               ("title", Json.String "Pick one");
               ("placeholder", Json.String "Filter things");
               ("currentIndex", Json.Number "1");
               ("hasSearch", Json.Bool true);
               ( "options",
                 Json.Array
                   [
                     Json.Object
                       [
                         ("title", Json.String "One");
                         ("category", Json.String "A");
                         ("footer", Json.String "f1");
                       ];
                     Json.Object
                       [
                         ("title", Json.String "Two");
                         ("category", Json.String "A");
                         ("description", Json.String "second");
                       ];
                     Json.Object
                       [
                         ("title", Json.String "Three");
                         ("disabled", Json.Bool true);
                       ];
                   ] );
               ( "actions",
                 Json.Array
                   [
                     Json.Object
                       [
                         ("bind", Json.String "ctrl+f");
                         ("title", Json.String "favorite");
                         ("selection", Json.String "required");
                       ];
                     Json.Object
                       [
                         ("bind", Json.String "ctrl+n");
                         ("title", Json.String "new");
                         ("selection", Json.String "none");
                       ];
                   ] );
             ]);
        let toasts = ref [] in
        let rec await () =
          let reply = read_json () in
          match str_field "type" reply with
          | "dialog_search" ->
              let query =
                String.lowercase_ascii (str_field "query" reply)
              in
              let contains haystack =
                let h = String.length haystack
                and n = String.length query in
                let rec go i =
                  i + n <= h
                  && (String.sub haystack i n = query || go (i + 1))
                in
                n = 0 || go 0
              in
              let indices =
                List.filter_map
                  (fun (index, title) ->
                    if contains (String.lowercase_ascii title) then
                      Some (Json.Number (string_of_int index))
                    else None)
                  (List.mapi (fun index title -> (index, title)) titles)
              in
              emit
                (Json.Object
                   [
                     ("type", Json.String "dialog_search_result");
                     ("seq", Json.Number "2");
                     ("indices", Json.Array indices);
                   ]);
              await ()
          | "dialog_action" ->
              let index =
                match field "index" reply with
                | Some (Json.Number n) -> int_of_string n
                | _ -> -1
              in
              let selected =
                match field "selected" reply with
                | Some (Json.Number n) -> int_of_string n
                | _ -> -1
              in
              if index = 0 && selected >= 0 then
                toasts := toast ("fav=" ^ values.(selected)) :: !toasts
              else if index = 1 then toasts := toast "new" :: !toasts;
              emit
                (Json.Object
                   [
                     ("type", Json.String "dialog_action_result");
                     ("error", Json.Null);
                   ]);
              await ()
          | "dialog_result" ->
              let pick =
                match field "value" reply with
                | Some (Json.Number n) -> values.(int_of_string n)
                | _ -> "undefined"
              in
              emit
                (Json.Object
                   [
                     ("type", Json.String "result");
                     ( "toasts",
                       Json.Array
                         (List.rev (toast ("pick=" ^ pick) :: !toasts)) );
                     ("slotTexts", Json.Array []);
                   ])
          | _ -> await ()
        in
        await ();
        loop ()
    | "cleanup" ->
        emit
          (Json.Object
             [ ("type", Json.String "cleaned"); ("toasts", Json.Array []) ])
    | _ -> loop ()
  in
  loop ()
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
       (* pre-rendered slot text with ANSI style; a slot with
          no text emits no slotTexts entry *)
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
  (* a JS TUI entry fails with the migration error, never a
     silent skip or a Bun/Node spawn *)
  let bad_dir = Filename.temp_file "tui17-bad" "" in
  Sys.remove bad_dir;
  Unix.mkdir bad_dir 0o755;
  write_file
    (Filename.concat bad_dir "index.mjs")
    "export default { id: \"bad\", setup(context) {} };\n";
  (match Tui_plugin_js.load bad_dir with
   | Ok _ -> failwith "JS TUI plugin should not load"
   | Error message ->
       assert (contains message "Migrate the plugin to OCaml"));
  (* a plugin whose setup fails reports its error line *)
  ignore
    (Sys.command
       (Printf.sprintf "cp %s %s"
          (Filename.quote (Filename.concat plugin_dir "tui"))
          (Filename.quote (Filename.concat bad_dir "tui"))));
  Unix.putenv "TUI17_BAD" "1";
  (match Tui_plugin_js.load bad_dir with
   | Ok _ -> failwith "failing setup should not load"
   | Error message ->
       assert (contains message "exactly one placement key"));
  Unix.putenv "TUI17_BAD" "0";
  print_endline "test_tui17 ok"
