(* par4: idle tick identity (no 500ms full redraw at rest) and
   grep literal schema description aligned with the original. *)
open Ocaml_opencode_lib

let () =
  let state =
    Tui_wiring.create_state ~width:80 ~height:24 ~directory:"."
      ~data:Tui_wiring.empty_data (Session.create_new ())
  in
  let ticked = Tui_app.tick state in
  assert (ticked == state);
  assert (not (Tui_app.toast_active state));
  let grep =
    List.find (fun (name, _, _) -> name = "grep") Tool_wire.overrides
  in
  let _, _, schema = grep in
  let text = Provider_openai.json_to_string schema in
  let needle = "alternation" in
  let rec contains i =
    i + String.length needle <= String.length text
    && (String.sub text i (String.length needle) = needle
       || contains (i + 1))
  in
  assert (contains 0);
  print_endline "test_par4 ok"
