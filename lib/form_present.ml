(* Form presentation seam (form.ts Form.ask + tui FormPrompt):
   the core form service blocks the asking tool until the attached
   surface answers. The TUI installs a presenter that renders the
   form as a dialog over the session; without one (serve, run,
   mini) the caller falls back to its own surface handling.
   Before this seam the TUI fell through to a cooked-terminal
   prompt while notty owned stdin in raw mode, so provider
   selection (websearch) and question forms hung invisibly. *)

type field = {
  key : string;
  title : string option;
  description : string option;
  type_ : string;
  required : bool;
  custom : bool;
  default : string option;
  options : (string * string * string option) list;
}

type outcome =
  | Answered of (string * Json.t) list
  | Cancelled

type presenter =
  session_id:string option ->
  title:string ->
  fields:field list ->
  timeout_ms:int option ->
  outcome option

let presenter : presenter option ref = ref None

let present ~session_id ~title ~fields ~timeout_ms =
  match !presenter with
  | None -> None
  | Some present -> present ~session_id ~title ~fields ~timeout_ms

(* routes/session/form.tsx FormPrompt view state: the form
   replaces the prompt in the session route (not a dialog).
   Single boolean/options field submits directly; multi-field
   forms get field tabs plus a Submit review tab. *)
type view = {
  view_title : string;
  view_fields : field list;
  tab : int; (* fields index, or List.length fields = review *)
  answers : (string * Json.t) list;
  selected : int;
  editing : bool; (* custom-answer textarea focused *)
  text : string; (* textual / custom input *)
  error : string;
}

type view_key =
  | Tab_key
  | Shift_tab_key
  | Up_key
  | Down_key
  | Enter_key
  | Space_key
  | Escape_key
  | Backspace_key
  | Char_key of string

let textual (field : field) =
  field.type_ = "number" || field.type_ = "integer"
  || (field.type_ = "string" && field.options = [])

let rows (field : field) =
  if field.type_ = "boolean" then
    [ (Json.Bool true, "Yes", None); (Json.Bool false, "No", None) ]
  else
    List.map
      (fun (value, label, description) ->
        (Json.String value, label, description))
      field.options

let has_custom (field : field) =
  field.custom
  && (field.type_ = "multiselect"
     || (field.type_ = "string" && field.options <> []))

(* form.tsx single memo: only a lone boolean or string-with-options
   field submits directly. A lone multiselect/textual field (e.g. a
   question with multiple=true) still gets field tabs plus the
   Submit review tab, so the user confirms once more at the end. *)
let single view =
  match view.view_fields with
  | [ field ] ->
      field.type_ = "boolean"
      || (field.type_ = "string" && field.options <> [])
  | _ -> false

let confirm view = view.tab >= List.length view.view_fields

let current_field view = List.nth_opt view.view_fields view.tab

let answer_of view key = List.assoc_opt key view.answers

let set_answer view key value =
  {
    view with
    answers =
      (key, value)
      :: List.filter (fun (k, _) -> k <> key) view.answers;
    error = "";
  }

let field_label (field : field) =
  Option.value field.title ~default:field.key

let selected_for view (field : field) =
  match answer_of view field.key with
  | None -> 0
  | Some value ->
      let rec find i = function
        | [] -> if has_custom field then List.length (rows field) else 0
        | (row_value, _, _) :: rest ->
            if row_value = value then i else find (i + 1) rest
      in
      find 0 (rows field)

let text_for view (field : field) =
  match answer_of view field.key with
  | Some (Json.String value)
    when textual field
         || not
              (List.exists
                 (fun (row_value, _, _) -> row_value = Json.String value)
                 (rows field)) ->
      value
  | Some (Json.Number value) -> value
  | _ -> Option.value field.default ~default:""

let focus_tab view tab =
  let count = List.length view.view_fields in
  let tab = ((tab mod (count + 1)) + count + 1) mod (count + 1) in
  let view = { view with tab; editing = false; error = "" } in
  match current_field view with
  | None -> view
  | Some field ->
      {
        view with
        selected = selected_for view field;
        text = text_for view field;
      }

let create_view ~title ~fields =
  let answers =
    List.filter_map
      (fun (field : field) ->
        match field.default with
        | None -> None
        | Some default ->
            if field.type_ = "boolean" then
              Some (field.key, Json.Bool (default = "true"))
            else if textual field && field.type_ <> "string" then
              Some (field.key, Json.Number default)
            else Some (field.key, Json.String default))
      fields
  in
  focus_tab
    {
      view_title = title;
      view_fields = fields;
      tab = 0;
      answers;
      selected = 0;
      editing = false;
      text = "";
      error = "";
    }
    0

let answered_count view =
  List.length
    (List.filter
       (fun (field : field) -> answer_of view field.key <> None)
       view.view_fields)

let validate view =
  List.find_map
    (fun (field : field) ->
      match answer_of view field.key with
      | None -> if field.required then Some "Answer required" else None
      | Some (Json.String "") when field.required ->
          Some "Answer required"
      | Some (Json.Array []) when field.required ->
          Some "Select at least one option"
      | _ -> None)
    view.view_fields

let advance view =
  if single view then
    match validate view with
    | Some error -> ({ view with error }, None)
    | None -> (view, Some (Answered view.answers))
  else (focus_tab view (view.tab + 1), None)

let drop_last text =
  match List.rev (Tui_util.graphemes text) with
  | [] -> text
  | last :: _ ->
      String.sub text 0 (String.length text - String.length last)

let toggle_multi view (field : field) value =
  let values =
    match answer_of view field.key with
    | Some (Json.Array values) -> values
    | _ -> []
  in
  let values =
    if List.mem value values then
      List.filter (fun v -> v <> value) values
    else values @ [ value ]
  in
  set_answer view field.key (Json.Array values)

(* form.tsx submitInput: tab/shift-tab commit the in-progress
   text/custom entry before switching fields, never discard it *)
let commit_text view =
  match current_field view with
  | None -> view
  | Some field ->
      if textual field then
        let text = String.trim view.text in
        if field.type_ = "number" || field.type_ = "integer" then
          match float_of_string_opt text with
          | Some number
            when field.type_ <> "integer" || Float.is_integer number ->
              set_answer view field.key
                (Json.Number
                   (if Float.is_integer number then
                      string_of_int (int_of_float number)
                    else string_of_float number))
          | _ -> view
        else set_answer view field.key (Json.String view.text)
      else if view.editing then
        if field.type_ = "multiselect" then
          let view =
            if String.trim view.text = "" then view
            else
              toggle_multi view field
                (Json.String (String.trim view.text))
          in
          { view with editing = false }
        else
          {
            (set_answer view field.key (Json.String view.text)) with
            editing = false;
          }
      else view

let rec step_view view key =
  match key with
  | Escape_key ->
      if view.editing then ({ view with editing = false }, None)
      else (view, Some Cancelled)
  | Tab_key ->
      if single view then (view, None)
      else
        let view = commit_text view in
        (focus_tab view (view.tab + 1), None)
  | Shift_tab_key ->
      if single view then (view, None)
      else
        let view = commit_text view in
        (focus_tab view (view.tab - 1), None)
  | _ -> (
      match current_field view with
      | None -> (
          (* review / Submit tab *)
          match key with
          | Enter_key -> (
              match validate view with
              | Some error -> ({ view with error }, None)
              | None -> (view, Some (Answered view.answers)))
          | _ -> (view, None))
      | Some field ->
          let row_count =
            List.length (rows field)
            + if has_custom field then 1 else 0
          in
          let move delta =
            if row_count = 0 then view
            else
              {
                view with
                selected =
                  ((view.selected + delta) mod row_count + row_count)
                  mod row_count;
              }
          in
          (match key with
          | Up_key -> (move (-1), None)
          | Down_key -> (move 1, None)
          | Char_key "k" when not (textual field) && not view.editing ->
              (move (-1), None)
          | Char_key "j" when not (textual field) && not view.editing ->
              (move 1, None)
          | Char_key digit
            when (not (textual field)) && not view.editing
                 && String.length digit = 1
                 && digit.[0] >= '1' && digit.[0] <= '9' ->
              let index = Char.code digit.[0] - Char.code '1' in
              if index < row_count then
                step_view { view with selected = index } Enter_key
              else (view, None)
          | Backspace_key when textual field || view.editing ->
              ({ view with text = drop_last view.text }, None)
          | Space_key when textual field || view.editing ->
              ({ view with text = view.text ^ " " }, None)
          | Char_key text when textual field || view.editing ->
              ({ view with text = view.text ^ text }, None)
          | Space_key when field.type_ = "multiselect" -> (
              match List.nth_opt (rows field) view.selected with
              | Some (value, _, _) -> (toggle_multi view field value, None)
              | None -> (view, None))
          | Enter_key ->
              if textual field then
                let text = String.trim view.text in
                if field.required && text = "" then
                  ({ view with error = "Answer required" }, None)
                else if
                  field.type_ = "number" || field.type_ = "integer"
                then
                  match float_of_string_opt text with
                  | None ->
                      ({ view with error = "Expected a number" }, None)
                  | Some number ->
                      if
                        field.type_ = "integer"
                        && not (Float.is_integer number)
                      then
                        ( { view with error = "Expected an integer" },
                          None )
                      else
                        advance
                          (set_answer view field.key
                             (Json.Number
                                (if Float.is_integer number then
                                   string_of_int (int_of_float number)
                                 else string_of_float number)))
                else
                  advance
                    (set_answer view field.key (Json.String view.text))
              else if
                has_custom field
                && view.selected = List.length (rows field)
              then
                if not view.editing then
                  ({ view with editing = true; text = text_for view field }, None)
                else if field.type_ = "multiselect" then
                  let view =
                    if String.trim view.text = "" then view
                    else
                      toggle_multi view field
                        (Json.String (String.trim view.text))
                  in
                  ({ view with editing = false }, None)
                else
                  advance
                    {
                      (set_answer view field.key
                         (Json.String view.text))
                      with
                      editing = false;
                    }
              else if field.type_ = "multiselect" then
                (* form.tsx selectOption toggles; advancing is
                   tab/right to the next field or Submit review *)
                (match List.nth_opt (rows field) view.selected with
                 | Some (value, _, _) -> (toggle_multi view field value, None)
                 | None -> (view, None))
              else (
                match List.nth_opt (rows field) view.selected with
                | Some (value, _, _) ->
                    advance (set_answer view field.key value)
                | None -> (view, None))
          | _ -> (view, None)))

let action_label view =
  if confirm view then "submit"
  else
    match current_field view with
    | None -> "submit"
    | Some field ->
        if field.type_ = "multiselect" then
          if view.editing then "done"
          else if has_custom field
                  && view.selected = List.length (rows field)
                  && view.text = "" then "edit"
          else "toggle"
        else if single view then "submit"
        else "confirm"

let display_value view (field : field) =
  match answer_of view field.key with
  | None -> if field.required then "(required)" else "(not answered)"
  | Some (Json.Array values) ->
      if values = [] then "(none)"
      else
        String.concat ", "
          (List.map
             (fun value ->
               match
                 List.find_opt
                   (fun (row_value, _, _) -> row_value = value)
                   (rows field)
               with
               | Some (_, label, _) -> label
               | None -> (
                   match value with
                   | Json.String s -> s
                   | Json.Bool b -> string_of_bool b
                   | Json.Number n -> n
                   | _ -> ""))
             values)
  | Some value -> (
      match
        List.find_opt
          (fun (row_value, _, _) -> row_value = value)
          (rows field)
      with
      | Some (_, label, _) -> label
      | None -> (
          match value with
          | Json.String s -> s
          | Json.Bool b -> string_of_bool b
          | Json.Number n -> n
          | _ -> ""))

(* form.tsx mouse layer: option onMouseMove/onMouseDown selects,
   onMouseUp selectOption (the Enter semantics); tab onMouseUp
   selectTabFromMouse (jump straight to that field / review). *)
let select_option view index = { view with selected = index }

let select_tab view tab = focus_tab view tab

let confirm_option view = step_view view Enter_key
