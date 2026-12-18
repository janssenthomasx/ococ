open Ocaml_opencode_lib

let () =
  (* dialog-model.tsx select(): model with variants and no saved
     variant replaces the model dialog with DialogVariant. *)
  let session = Session.create_new () in
  let tui =
    Tui.create ~agent:"build" ~model:"m0" ~provider:"p0" session
  in
  let variants = [ "low"; "medium"; "high" ] in
  let state =
    Tui_app.create
      ~model_variants:[ ("p1/m1", variants); ("p2/m2", []) ]
      tui
  in
  let state, action = Tui_app.select_dialog state Tui_app.Models "p1/m1" in
  assert (action = Tui_app.Model_selected "p1/m1");
  assert ((Tui_app.tui state).Tui.model = "m1");
  assert (state.Tui_app.dialog <> None);
  assert (state.Tui_app.variants = variants);
  (* Select variant: Default first, then named in catalog order *)
  let rendered = Tui_app.render_lines ~color:false ~width:80 ~height:24 state in
  let text = String.concat "\n" rendered in
  let contains needle =
    let n = String.length needle and h = String.length text in
    let rec go i =
      i + n <= h && (String.sub text i n = needle || go (i + 1))
    in
    go 0
  in
  assert (contains "Select variant");
  assert (contains "Default");
  assert (contains "high");
  (* choosing high syncs tui variant + closes *)
  let state, action = Tui_app.select_dialog state Tui_app.Variants "high" in
  assert (action = Tui_app.Variant_selected (Some "high"));
  assert ((Tui_app.tui state).Tui.variant = Some "high");
  assert (state.Tui_app.dialog = None);
  (* model without variants: no variant dialog *)
  let state, _ = Tui_app.select_dialog state Tui_app.Models "p2/m2" in
  assert (state.Tui_app.dialog = None);
  assert ((Tui_app.tui state).Tui.variant = None);
  print_endline "test_effort ok"
