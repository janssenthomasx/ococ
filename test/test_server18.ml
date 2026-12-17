open Ocaml_opencode_lib

(* Batch28 server18: reference.updated publish reaches the SSE
   feed; console log capture rings, sinks and seeds the overlay. *)

let check name cond = if not cond then failwith ("FAIL " ^ name)
let contains hay needle =
  let hl = String.length hay and nl = String.length needle in
  let rec go i = i + nl <= hl && (String.sub hay i nl = needle || go (i + 1)) in
  nl = 0 || go 0

let () =
  (* --- reference publish -> SSE --- *)
  let bus = Server_sse.create_bus () in
  let producer = Server_events.create bus in
  let sub = Server_sse.subscribe bus ~types:[ "reference.updated" ] () in
  let published = ref 0 in
  let service =
    Reference.make_service ~repos:"/tmp/repos"
      ~ensure:(fun _ -> ())
      ~publish:(fun () ->
        incr published;
        Server_events.publish producer ~type_:Reference.updated_event
          ~data:(Json.Object []))
      ~schedule:(fun _ _ -> fun () -> ())
  in
  Reference.transform service (fun editor ->
      editor.Reference.add "docs"
        (Reference.Local
           { path = "/tmp/docs"; description = None; hidden = None }));
  check "publish fired" (!published >= 1);
  (match Server_sse.poll sub with
   | Some (Ok frame) ->
       check "sse frame type" (contains frame "reference.updated");
       check "sse frame empty data" (contains frame "\"data\":{}")
   | _ -> failwith "FAIL sse frame missing");
  (* unchanged re-registration does not republish (State.changes) *)
  let before = !published in
  Reference.reload service;
  check "no republish when unchanged" (!published = before);

  (* --- console capture --- *)
  Logging.set_sink None;
  Logging.warn "server18-warn-line";
  check "ring holds warn"
    (List.exists (fun l -> contains l "WARN server18-warn-line")
       (Logging.recent ()));
  let fed = ref [] in
  Logging.set_sink (Some (fun line -> fed := line :: !fed));
  Logging.error "server18-error-line\nsecond-line";
  Logging.set_sink None;
  check "sink fed error"
    (List.exists (fun l -> contains l "ERROR server18-error-line") !fed);
  check "sink fed multiline"
    (List.exists (fun l -> contains l "ERROR second-line") !fed);
  (* seed + live feed into the TUI overlay, as wiring does *)
  List.iter Tui_app.console_log (Logging.recent ());
  Logging.set_sink (Some Tui_app.console_log);
  Logging.info "server18-live-line";
  Logging.set_sink None;
  let captured = Tui_app.console_captured () in
  check "overlay seeded"
    (List.exists (fun l -> contains l "server18-warn-line") captured);
  check "overlay live"
    (List.exists (fun l -> contains l "INFO server18-live-line") captured);
  print_endline "test_server18 ok"
