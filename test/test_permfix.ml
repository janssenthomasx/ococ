(* Permission final confirmation (permission.shared.ts always stage):
   select Always + enter opens Confirm/Cancel dialogue, no reply yet;
   Confirm replies Always, Cancel/esc return to the options. *)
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
let left = decode_one "\027[D"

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

let to_always_confirm state =
  let state, _ = Tui_live.step_term_event state right in
  let state, action = Tui_live.step_term_event state enter in
  assert (action = Tui_live.Continue);
  assert (Tui_live.awaiting_permission state);
  let text = render state in
  assert (contains text "Always allow");
  assert (contains text "Confirm");
  assert (contains text "Cancel");
  assert (contains text "esc cancel");
  assert (contains text "always allow the following patterns");
  state

let () =
  (* Always + enter -> confirmation; Confirm + enter -> Always reply *)
  let request, state = make () in
  let state = to_always_confirm state in
  let state, action = Tui_live.step_term_event state enter in
  (match action with
   | Tui_live.Permission_reply reply ->
       assert (reply.decision = Permission.Always);
       assert (reply.request_id = request.id)
   | _ -> assert false);
  assert (not (Tui_live.awaiting_permission state));
  (* Cancel returns to options with Always selected; esc in confirm
     stage also cancels back, then Once still replies immediately *)
  let _, state = make () in
  let state = to_always_confirm state in
  let state, _ = Tui_live.step_term_event state right in
  let state, action = Tui_live.step_term_event state enter in
  assert (action = Tui_live.Continue);
  assert (contains (render state) "Allow once");
  let state, action = Tui_live.step_term_event state enter in
  assert (action = Tui_live.Continue);
  assert (contains (render state) "Confirm");
  let state, action = Tui_live.step_term_event state esc in
  assert (action = Tui_live.Continue);
  assert (contains (render state) "Allow once");
  let state, _ = Tui_live.step_term_event state left in
  let _, action = Tui_live.step_term_event state enter in
  (match action with
   | Tui_live.Permission_reply reply ->
       assert (reply.decision = Permission.Once)
   | _ -> assert false);
  (* mouse geometry in confirm stage hits Confirm/Cancel *)
  let _, state = make () in
  let state = to_always_confirm state in
  assert (
    Tui_live.permission_option_at ~width:100 state 4
    = Some Mini_service.Confirm);
  print_endline "test_permfix ok"
