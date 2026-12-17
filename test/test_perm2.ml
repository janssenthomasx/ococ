(* question/permission final confirmation (form.tsx): a lone
   multiselect or textual field is not "single", so selecting
   options lands on the Submit review tab and the user confirms
   once more before the answer is sent. *)
open Ocaml_opencode_lib
let field key type_ options : Form_present.field =
  {
    key;
    title = Some key;
    description = None;
    type_;
    required = true;
    custom = true;
    default = None;
    options;
  }

let () =
  (* single multiselect question: toggle, tab to Submit, confirm *)
  let view =
    Form_present.create_view ~title:"Pick"
      ~fields:
        [
          field "tags" "multiselect"
            [ ("a", "Alpha", None); ("b", "Beta", None) ];
        ]
  in
  assert (not (Form_present.single view));
  assert (Form_present.action_label view = "toggle");
  let view, outcome = Form_present.step_view view Form_present.Enter_key in
  assert (outcome = None && not (Form_present.confirm view));
  let view, outcome = Form_present.step_view view Form_present.Tab_key in
  assert (outcome = None && Form_present.confirm view);
  assert (Form_present.action_label view = "submit");
  let _, outcome = Form_present.step_view view Form_present.Enter_key in
  (match outcome with
   | Some (Form_present.Answered answers) ->
       assert (
         List.assoc_opt "tags" answers
         = Some (Json.Array [ Json.String "a" ]))
   | _ -> assert false);
  (* digit keys select immediately (form.tsx number binds) *)
  let view =
    Form_present.create_view ~title:"Pick"
      ~fields:
        [
          field "tags" "multiselect"
            [ ("a", "Alpha", None); ("b", "Beta", None) ];
        ]
  in
  let view, outcome =
    Form_present.step_view view (Form_present.Char_key "2")
  in
  assert (outcome = None);
  assert (
    Form_present.answer_of view "tags"
    = Some (Json.Array [ Json.String "b" ]));
  (* single textual field also reviews before submit *)
  let view =
    Form_present.create_view ~title:"Name"
      ~fields:[ field "name" "string" [] ]
  in
  assert (not (Form_present.single view));
  assert (Form_present.action_label view = "confirm");
  let view, _ = Form_present.step_view view (Form_present.Char_key "x") in
  let view, outcome = Form_present.step_view view Form_present.Enter_key in
  assert (outcome = None && Form_present.confirm view);
  let _, outcome = Form_present.step_view view Form_present.Enter_key in
  (match outcome with
   | Some (Form_present.Answered answers) ->
       assert (List.assoc_opt "name" answers = Some (Json.String "x"))
   | _ -> assert false);
  (* lone boolean / string-options still submit directly *)
  let view =
    Form_present.create_view ~title:"Ok?"
      ~fields:[ field "ok" "boolean" [] ]
  in
  assert (Form_present.single view);
  let _, outcome = Form_present.step_view view Form_present.Enter_key in
  assert (outcome <> None);
  print_endline "test_perm2 ok"
