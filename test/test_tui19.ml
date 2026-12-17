(* Batch26 tui19: panel render input/focus, dialog fit/tight,
   leader config validation, OCaml plugin reactive slots. *)

open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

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
  (* --- leader config (config/index.tsx leader.timeout) --- *)
  let cfg json =
    match Json.parse json with Ok value -> value | Error _ -> Json.Null
  in
  assert (Tui_data.leader_timeout_of_config (cfg "{}") = 2000);
  assert (
    Tui_data.leader_timeout_of_config
      (cfg {|{"leader":{"timeout":500}}|})
    = 500);
  assert (
    Tui_data.leader_timeout_of_config (cfg {|{"leader_timeout":750}|})
    = 750);
  (* v2 wins over v1 *)
  assert (
    Tui_data.leader_timeout_of_config
      (cfg {|{"leader":{"timeout":500},"leader_timeout":750}|})
    = 500);
  (* Schema.Int > 0: zero/negative/float/string fall back *)
  assert (
    Tui_data.leader_timeout_of_config
      (cfg {|{"leader":{"timeout":0}}|})
    = 2000);
  assert (
    Tui_data.leader_timeout_of_config
      (cfg {|{"leader":{"timeout":-5}}|})
    = 2000);
  assert (
    Tui_data.leader_timeout_of_config
      (cfg {|{"leader":{"timeout":1.5}}|})
    = 2000);
  assert (
    Tui_data.leader_timeout_of_config
      (cfg {|{"leader":{"timeout":"500"}}|})
    = 2000);

  (* --- dialog fit/tight (ui/dialog.tsx) --- *)
  let options =
    List.init 8 (fun i ->
        Tui_dialog.make_item ~value:(string_of_int i)
          ~title:(Printf.sprintf "item-%d" i) ())
  in
  let long_description = String.concat " " (List.init 120 (fun _ -> "word")) in
  let fit_dialog =
    Tui_dialog.create ~color_enabled:false ~kind:Tui_dialog.Commands
      ~title:"T" ~title_placeholder:"Search" ~fit:true
      ~description:long_description
      ~footer_actions:[ ("select", "enter") ] options
  in
  let plain_dialog =
    Tui_dialog.create ~color_enabled:false ~kind:Tui_dialog.Commands
      ~title:"T" ~title_placeholder:"Search"
      ~description:long_description
      ~footer_actions:[ ("select", "enter") ] options
  in
  (* tall terminal: fit keeps the usual top gap, not tight *)
  let lay = Tui_dialog.layout ~width:100 ~height:40 fit_dialog in
  assert (not lay.tight);
  assert (lay.box_y = 10);
  (* short terminal: fit raises the box so nothing is cut *)
  let lay = Tui_dialog.layout ~width:100 ~height:16 fit_dialog in
  let plain = Tui_dialog.layout ~width:100 ~height:16 plain_dialog in
  assert (plain.box_y = 4);
  assert (lay.box_y < plain.box_y);
  assert (lay.box_y = 0);
  (* very short: tight drops pad/gap rows *)
  let lay = Tui_dialog.layout ~width:100 ~height:10 fit_dialog in
  assert lay.tight;
  assert (lay.header_y = lay.box_y);
  assert (lay.list_y = lay.box_y + lay.header_height);
  let rendered =
    Tui_dialog.render_lines ~color:false ~width:100 ~height:10
      fit_dialog
  in
  assert (List.length rendered = 10);
  assert (contains (String.concat "\n" rendered) "T");
  (* pixel dialog_image fit/tight helpers *)
  assert (Tui_pixel.dialog_tight ~fit:true ~height:10 ~content_height:12);
  assert (
    not (Tui_pixel.dialog_tight ~fit:false ~height:10 ~content_height:12));
  assert (
    Tui_pixel.dialog_top ~fit:true ~centered:false ~height:16
      ~content_height:14 ~tight:false
    = 3);
  assert (
    Tui_pixel.dialog_top ~fit:false ~centered:false ~height:16
      ~content_height:14 ~tight:false
    = 4);

  (* --- panel render input + focus events (app state) --- *)
  let session = Session.create_new ~title:"Panel" () in
  ignore
    (Session.add_message session
       (Message.User
          {
            base =
              { id = "msg_u"; metadata = None; time_created = 1_000L };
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
  let screens =
    {
      Tui_screens.default_data with
      plugin_panel = Some ("plug", "mypanel", "panel");
      plugin_slot_texts = [ ("append", "session.panel", "old") ];
    }
  in
  let state =
    Tui_app.create ~width:160 ~height:40 ~screens tui
  in
  let input = Tui_app.plugin_slot_input state in
  assert (input.name = "mypanel");
  assert (input.presentation = "panel");
  assert (input.session_id = session.Session.id);
  assert (input.width > 0);
  assert (not input.focused);
  (* focus callback event *)
  let state =
    Tui_app.apply_plugin_slots state
      [ ("append", "session.panel", "new") ]
      [ Tui_plugin_js.Panel_focus ]
  in
  assert state.plugin_panel_focused;
  assert ((Tui_app.plugin_slot_input state).focused);
  (* toggleFullscreen event *)
  let state =
    Tui_app.apply_plugin_slots state []
      [ Tui_plugin_js.Panel_toggle "fullscreen" ]
  in
  assert ((Tui_app.plugin_slot_input state).presentation = "fullscreen");
  (* close event *)
  let state =
    Tui_app.apply_plugin_slots state [] [ Tui_plugin_js.Panel_close ]
  in
  assert (state.screens.plugin_panel = None);
  assert (not state.plugin_panel_focused);

  (* --- OCaml plugin: real input, reactive slots, callbacks --- *)
  let dir = Filename.temp_file "tui19" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  compile_tui_plugin dir {|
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

let count = ref 1

let slot_text input =
  let name = str_field "name" input in
  let session_id = str_field "sessionID" input in
  let width =
    match field "width" input with
    | Some (Json.Number n) -> int_of_string n
    | _ -> 0
  in
  let presentation = str_field "presentation" input in
  let focused =
    match field "focused" input with
    | Some (Json.Bool b) -> b
    | _ -> false
  in
  Printf.sprintf "name=%s sid=%s w=%d pres=%s foc=%b count=%d\n%s\n%s"
    name session_id width presentation focused !count
    (if !count > 1 then "big" else "small")
    (if !count > 1 then "row-a\nrow-b" else "row-a")

let () =
  emit
    (Json.Object
       [
         ("type", Json.String "panel_open");
         ("name", Json.String "mypanel");
         ("presentation", Json.String "panel");
       ]);
  emit
    (Json.Object
       [
         ("type", Json.String "ready");
         ("id", Json.String "panelplug");
         ( "commands",
           Json.Array
             [
               Json.Object
                 [
                   ("key", Json.String "panelplug.bump");
                   ("id", Json.String "panelplug.bump");
                   ("title", Json.String "Bump");
                 ];
             ] );
         ("bindings", Json.Array []);
         ("modes", Json.Array []);
         ("toasts", Json.Array []);
         ("slots", Json.Array [ Json.String "append:session.panel" ]);
         ("slotTexts", Json.Array []);
         ("pages", Json.Array []);
       ]);
  let rec loop () =
    let msg = read_json () in
    match str_field "type" msg with
    | "slot_render" ->
        let input =
          match field "input" msg with
          | Some input -> input
          | None -> Json.Null
        in
        (match field "focused" input with
         | Some (Json.Bool true) ->
             emit
               (Json.Object
                  [
                    ("type", Json.String "panel_toggle");
                    ("presentation", Json.String "fullscreen");
                  ])
         | _ -> ());
        emit
          (Json.Object
             [
               ("type", Json.String "slot_texts_result");
               ( "slotTexts",
                 Json.Array
                   [
                     Json.Object
                       [
                         ("placement", Json.String "append");
                         ("path", Json.String "session.panel");
                         ("text", Json.String (slot_text input));
                       ];
                   ] );
               ("toasts", Json.Array []);
             ]);
        loop ()
    | "dispatch" ->
        count := 2;
        emit
          (Json.Object
             [
               ("type", Json.String "result");
               ("toasts", Json.Array []);
             ]);
        loop ()
    | "cleanup" ->
        emit
          (Json.Object
             [ ("type", Json.String "cleaned"); ("toasts", Json.Array []) ])
    | _ -> loop ()
  in
  loop ()
|};
  let entry = Filename.concat dir "tui" in
  (match Tui_plugin_js.load entry with
   | Error message -> failwith ("load: " ^ message)
   | Ok loaded ->
       let input : Tui_plugin_js.slot_input =
         {
           session_id = "ses_1";
           name = "mypanel";
           width = 42;
           presentation = "panel";
           focused = false;
         }
       in
       let texts, events = Tui_plugin_js.render_slots loaded input in
       let joined =
         String.concat "\n" (List.map (fun (_, _, t) -> t) texts)
       in
       assert (contains joined "name=mypanel");
       assert (contains joined "sid=ses_1");
       assert (contains joined "w=42");
       assert (contains joined "pres=panel");
       assert (contains joined "foc=false");
       assert (contains joined "count=1");
       assert (contains joined "small");
       assert (contains joined "row-a");
       assert (not (contains joined "row-b"));
       assert (events = []);
       (* dispatch mutates plugin state; re-render is reactive *)
       (match Tui_plugin_js.dispatch loaded ~id:"panelplug.bump" () with
        | Ok _ -> ()
        | Error message -> failwith ("dispatch: " ^ message));
       let texts, _ = Tui_plugin_js.render_slots loaded input in
       let joined =
         String.concat "\n" (List.map (fun (_, _, t) -> t) texts)
       in
       assert (contains joined "count=2");
       assert (contains joined "big");
       assert (contains joined "row-b");
       (* focused input: render callback toggleFullscreen fires *)
       let _texts, events =
         Tui_plugin_js.render_slots loaded
           { input with focused = true }
       in
       assert (
         List.exists
           (function
             | Tui_plugin_js.Panel_toggle "fullscreen" -> true
             | _ -> false)
           events);
       Tui_plugin_js.deactivate loaded);
  print_endline "test_tui19 ok"
