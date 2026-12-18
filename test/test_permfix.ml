(* Permission Always (routes/session/permission.tsx onSelect):
   selecting Always + enter replies Always immediately in the
   main TUI; the Confirm/Cancel stage is mini-only
   (mini/permission.shared.ts). The always patterns preview
   while the option is highlighted. app.exit bindings
   (ctrl+c/ctrl+d) dismiss as reject. *)
open Ocaml_opencode_lib

let contains h n =
  let hl = String.length h and nl = String.length n in
  let rec go i =
    if i + nl > hl then false
    else if String.sub h i nl = n then true
    else go (i + 1)
  in
  nl = 0 || go 0

let render state =
  Tui_live.render_lines ~color:false ~width:100 ~height:24 state
  |> String.concat "\n"

let decode_one bytes =
  let filter = Notty.Unescape.create () in
  let b = Bytes.of_string bytes in
  Notty.Unescape.input filter b 0 (Bytes.length b);
  Notty.Unescape.input filter b 0 0;
  match Notty.Unescape.next filter with
  | #Notty.Unescape.event as event -> event
  | _ -> assert false

let esc = decode_one "\027"
let enter = decode_one "\r"
let right = decode_one "\027[C"
let ctrl_d = decode_one "\004"

let make () =
  let session = Session.create_new () in
  let tui =
    Tui.create ~model:"test-model" ~provider:"test" ~directory:"/tmp"
      ~color_enabled:false session
  in
  let state = Tui_live.create ~width:100 ~height:24 tui in
  let request =
    Permission.make_request ~session_id:"ses_test" ~action:"edit"
      ~resources:[ "src/main.ml" ] ~save:[ "src/*" ] ()
  in
  (request, Tui_live.request_permission state request)

let () =
  (* highlight Always previews patterns; enter replies at once *)
  let request, state = make () in
  let state, action = Tui_live.step_term_event state right in
  assert (action = Tui_live.Continue);
  let text = render state in
  assert (contains text "Always allow");
  assert (contains text "always allow the following patterns");
  assert (not (contains text "Confirm"));
  let state, action = Tui_live.step_term_event state enter in
  (match action with
   | Tui_live.Permission_reply reply ->
       assert (reply.decision = Permission.Always);
       assert (reply.request_id = request.id)
   | _ -> assert false);
  assert (not (Tui_live.awaiting_permission state));
  (* esc dismisses as reject; ctrl+d (app.exit) also dismisses *)
  let _, state = make () in
  let _, action = Tui_live.step_term_event state esc in
  (match action with
   | Tui_live.Permission_reply reply ->
       assert (reply.decision = Permission.Reject)
   | _ -> assert false);
  let _, state = make () in
  let _, action = Tui_live.step_term_event state ctrl_d in
  (match action with
   | Tui_live.Permission_reply reply ->
       assert (reply.decision = Permission.Reject)
   | _ -> assert false);
  print_endline "test_permfix ok"
