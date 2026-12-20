(* Session_deep stub: the form-state surface form_ask_of_state
   and the elicitation reply/cancel paths use. A scripted
   auto-settlement queue settles each created form at once
   (answered with the scripted answer, or cancelled), so the
   wiring's poll loop resolves on its first read; a scripted
   "pending" leaves it for form_reply / form_cancel. Field and
   answer validation are not mirrored (G363). *)

type form_entry = {
  form_id : string;
  session_id : string;
  title : string;
  metadata : Json.t option;
  fields : Json.t list;
  mutable state : Json.t;
}

type state = {
  forms : (string, form_entry) Hashtbl.t;
  mutable auto : [ `Answered of (string * Json.t) list | `Cancelled | `Pending ] list;
  mutable next_id : int;
}

type form_create_error =
  | Form_already_exists of string
  | Form_invalid of string

type form_settle_error =
  | Form_not_found
  | Form_already_settled
  | Form_invalid_answer of string

let make_state () = { forms = Hashtbl.create 8; auto = []; next_id = 0 }

let script_auto state settlements = state.auto <- state.auto @ settlements

let form_get state id = Hashtbl.find_opt state.forms id

let form_create state ~id ~session_id ~title ~metadata ~fields =
  let id =
    match id with
    | Some id -> id
    | None ->
        state.next_id <- state.next_id + 1;
        "frm_" ^ string_of_int state.next_id
  in
  if Hashtbl.mem state.forms id then Error (Form_already_exists id)
  else
    let entry =
      {
        form_id = id;
        session_id;
        title;
        metadata;
        fields;
        state = Json.Object [ ("status", Json.String "pending") ];
      }
    in
    Hashtbl.replace state.forms id entry;
    Mwlog.add
      (Printf.sprintf "form.create %s session=%s title=%s fields=%s" id
         session_id title
         (Json.to_string (Json.Array fields)));
    (match state.auto with
     | settlement :: rest ->
         state.auto <- rest;
         (match settlement with
          | `Answered answer ->
              entry.state <-
                Json.Object
                  [
                    ("status", Json.String "answered");
                    ("answer", Json.Object answer);
                  ]
          | `Cancelled ->
              entry.state <- Json.Object [ ("status", Json.String "cancelled") ]
          | `Pending -> ())
     | [] -> ());
    Ok entry

let form_reply state ~id ~answer =
  match form_get state id with
  | None -> Error Form_not_found
  | Some entry ->
      if Json.find "status" entry.state <> Some (Json.String "pending") then
        Error Form_already_settled
      else begin
        entry.state <-
          Json.Object
            [
              ("status", Json.String "answered");
              ("answer", Json.Object answer);
            ];
        Mwlog.add
          (Printf.sprintf "form.reply %s %s" id
             (Json.to_string (Json.Object answer)));
        Ok ()
      end

let form_cancel state ~id ~message =
  match form_get state id with
  | None -> Error Form_not_found
  | Some entry ->
      if Json.find "status" entry.state <> Some (Json.String "pending") then
        Error Form_already_settled
      else begin
        entry.state <-
          Json.Object
            ([ ("status", Json.String "cancelled") ]
            @
            match message with
            | Some message -> [ ("message", Json.String message) ]
            | None -> []);
        Mwlog.add (Printf.sprintf "form.cancel %s" id);
        Ok ()
      end
