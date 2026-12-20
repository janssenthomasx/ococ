type field = { name:string; label:string }
type view = { title:string; fields:field list; step:int;
              answers:string list }
let view_s v =
  Printf.sprintf "title=%s fields=[%s] step=%d answers=[%s]"
    (Twlog.esc v.title)
    (String.concat ";" (List.map (fun f ->
       Twlog.esc f.name ^ "=" ^ Twlog.esc f.label) v.fields))
    v.step (Twlog.list_s v.answers)
let create_view ~title ~fields =
  let v = { title; fields; step=0; answers=[] } in
  Twlog.logf "form_present.create_view %s" (view_s v); v
type outcome = Cancelled | Submitted of string list
let outcome_s = function Cancelled -> "cancelled"
  | Submitted answers -> "submitted:[" ^ Twlog.list_s answers ^ "]"
type key = Tab_key | Shift_tab_key | Up_key | Down_key | Enter_key
         | Escape_key | Backspace_key | Space_key | Char_key of string
let key_s = function Tab_key -> "tab" | Shift_tab_key -> "shift_tab"
  | Up_key -> "up" | Down_key -> "down" | Enter_key -> "enter"
  | Escape_key -> "escape" | Backspace_key -> "backspace"
  | Space_key -> "space" | Char_key s -> "char:" ^ Twlog.esc s
let step_view view key =
  (* face: escape cancels, enter advances/submits, char appends to
     the current answer; scripted outcome overrides via queue *)
  let script = Twlog.pop "form_step" in
  let next, outcome =
    match script with
    | Some "cancelled" -> (view, Some Cancelled)
    | Some s when String.length s > 10 && String.sub s 0 10 = "submitted:" ->
        (view, Some (Submitted [String.sub s 10 (String.length s - 10)]))
    | _ ->
        (match key with
         | Escape_key -> (view, Some Cancelled)
         | Enter_key ->
             if view.step + 1 >= List.length view.fields
             then (view, Some (Submitted view.answers))
             else ({ view with step = view.step + 1 }, None)
         | Char_key text ->
             ({ view with answers = view.answers @ [text] }, None)
         | _ -> (view, None)) in
  Twlog.logf "form_present.step_view view=%s key=%s -> view=%s outcome=%s"
    (view_s view) (key_s key) (view_s next)
    (match outcome with Some o -> outcome_s o | None -> "-");
  (next, outcome)
type presenter_fn = session_id:string option -> title:string ->
  fields:field list -> timeout_ms:int option -> outcome option
let presenter : presenter_fn option ref = ref None
