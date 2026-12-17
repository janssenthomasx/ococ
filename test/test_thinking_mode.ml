open Ocaml_opencode_lib

let () =
  (* cycleModelVariant: default -> first named -> ... -> default *)
  let variants = [ "default"; "low"; "high" ] in
  assert (Tui_app.cycle_variant_value None variants = Some "low");
  assert (Tui_app.cycle_variant_value (Some "low") variants = Some "high");
  assert (Tui_app.cycle_variant_value (Some "high") variants = None);
  assert (Tui_app.cycle_variant_value (Some "bogus") variants = None);
  assert (Tui_app.cycle_variant_value None [] = None);
  assert (Tui_app.cycle_variant_value None [ "default" ] = None);
  (* state: variants fed, ctrl+t cycle syncs metadata + request *)
  let session = Session.create_new () in
  let tui =
    Tui.create ~agent:"build" ~model:"m1" ~provider:"p1" session
  in
  let state =
    Tui_app.create ~variants ~model_variants:[ ("p1/m1", variants) ] tui
  in
  let state, action = Tui_app.dispatch_command state "variant.cycle" in
  assert (action = Tui_app.Variant_selected (Some "low"));
  assert ((Tui_app.tui state).Tui.variant = Some "low");
  assert (state.Tui_app.variant_current = Some "low");
  let state, _ = Tui_app.dispatch_command state "variant.cycle" in
  assert ((Tui_app.tui state).Tui.variant = Some "high");
  (* /variants dialog opens with entries, select syncs *)
  let state, _ = Tui_app.dispatch_command state "variant.list" in
  assert (state.Tui_app.dialog <> None);
  let state, action =
    Tui_app.select_dialog state Tui_app.Variants "default"
  in
  assert (action = Tui_app.Variant_selected None);
  assert ((Tui_app.tui state).Tui.variant = None);
  (* empty variants: toast, no dialog *)
  let state2 = Tui_app.create tui in
  let state2, _ = Tui_app.dispatch_command state2 "variant.list" in
  assert (state2.Tui_app.dialog = None);
  print_endline "test_thinking_mode ok"
