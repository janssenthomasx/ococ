open Ocaml_opencode_lib

(* Batch27 server17: app.console / service.restart /
   location.reload wiring execution, bus routing on the SSE feed. *)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let drain sub =
  let rec go acc =
    match Server_sse.poll sub with
    | Some (Ok frame) -> go (frame :: acc)
    | _ -> List.rev acc
  in
  go []

let loc directory : Bus.Routing.location =
  { directory; workspace_id = None }

let session_event type_ session_id extra =
  Server_sse.make_event ~type_
    ~data:
      (Json.Object
         (("sessionID", Json.String session_id) :: extra))
    ()

let () =
  (* --- bus routing on SSE: scoped vs global subscribers --- *)
  let bus = Server_sse.create_bus () in
  let global = Server_sse.subscribe bus () in
  let scoped_a = Server_sse.subscribe bus ~scope:(loc "/a") () in
  let scoped_b = Server_sse.subscribe bus ~scope:(loc "/b") () in
  let location_json directory =
    Json.Object [ ("directory", Json.String directory) ]
  in
  (* created in /a: global + A, not B *)
  Server_sse.publish bus
    (session_event "session.created" "ses_1"
       [ ("location", location_json "/a") ]);
  assert (List.length (drain global) = 1);
  assert (List.length (drain scoped_a) = 1);
  assert (drain scoped_b = []);
  (* unlocated session event routes to owner /a *)
  Server_sse.publish bus (session_event "session.renamed" "ses_1" []);
  assert (List.length (drain global) = 1);
  assert (List.length (drain scoped_a) = 1);
  assert (drain scoped_b = []);
  (* broadcast reaches every scope *)
  Server_sse.publish bus
    (Server_sse.make_event ~type_:"config.updated"
       ~data:(Json.Object []) ());
  assert (List.length (drain global) = 1);
  assert (List.length (drain scoped_a) = 1);
  assert (List.length (drain scoped_b) = 1);
  (* moved /a -> /b reaches both owners, later events only /b *)
  Server_sse.publish bus
    (session_event "session.moved" "ses_1"
       [ ("location", location_json "/b") ]);
  assert (List.length (drain global) = 1);
  assert (List.length (drain scoped_a) = 1);
  assert (List.length (drain scoped_b) = 1);
  Server_sse.publish bus (session_event "session.renamed" "ses_1" []);
  assert (List.length (drain global) = 1);
  assert (drain scoped_a = []);
  assert (List.length (drain scoped_b) = 1);
  (* deleted reaches owner /b then releases ownership *)
  Server_sse.publish bus (session_event "session.deleted" "ses_1" []);
  assert (List.length (drain global) = 1);
  assert (drain scoped_a = []);
  assert (List.length (drain scoped_b) = 1);
  (* explicit envelope location scopes a non-session event *)
  Server_sse.publish bus
    (Server_sse.make_event ~type_:"config.updated"
       ~data:(Json.Object []) ~location:(location_json "/a") ());
  assert (List.length (drain global) = 1);
  assert (List.length (drain scoped_a) = 1);
  assert (drain scoped_b = []);
  (* types filter still applies within scope *)
  let scoped_typed =
    Server_sse.subscribe bus ~scope:(loc "/a")
      ~types:[ "session.created" ] ()
  in
  Server_sse.publish bus
    (session_event "session.created" "ses_2"
       [ ("location", location_json "/a") ]);
  Server_sse.publish bus (session_event "session.renamed" "ses_2" []);
  assert (List.length (drain scoped_typed) = 1);
  ignore (drain global);
  ignore (drain scoped_a);
  ignore (drain scoped_b);

  (* --- app.console toggles the renderer console overlay --- *)
  let session = Session.create_new () in
  let tui =
    Tui.create ~model:"big-pickle" ~provider:"opencode"
      ~model_label:"Big Pickle" ~provider_label:"OpenCode"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  let state = Tui_app.create ~width:120 ~height:40 tui in
  assert (not (Tui_app.console_is_open ()));
  Tui_app.console_log "hello-console-line";
  let state, action = Tui_app.dispatch_command state "app.console" in
  assert (action = Tui_app.Continue);
  assert (Tui_app.console_is_open ());
  let lines = Tui_app.render_lines ~color:false ~width:120 ~height:40 state in
  assert (List.length lines = 40);
  assert
    (List.exists (fun line -> contains line "hello-console-line") lines);
  assert (List.exists (fun line -> contains line "Console") lines);
  let state, action = Tui_app.dispatch_command state "app.console" in
  assert (action = Tui_app.Continue);
  assert (not (Tui_app.console_is_open ()));
  let lines = Tui_app.render_lines ~color:false ~width:120 ~height:40 state in
  assert
    (not
       (List.exists
          (fun line -> contains line "hello-console-line")
          lines));

  (* --- service.restart / location.reload reach wiring --- *)
  let _, action = Tui_app.dispatch_command state "service.restart" in
  assert (action = Tui_app.Command "service.restart");
  let _, action = Tui_app.dispatch_command state "location.reload" in
  assert (action = Tui_app.Command "location.reload");
  (* wiring hooks exist with working defaults *)
  assert (Tui_wiring.default_hooks.on_service_restart () = Ok ());
  assert (Tui_wiring.default_hooks.on_location_reload () = Ok ());
  print_endline "test_server17 ok"
