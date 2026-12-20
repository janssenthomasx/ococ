(* Session_deep stub: inbox_item/form_entry types,
   form_info_json, inbox_list/find_inbox copied from
   lib/session_deep.ml over a scripted inbox list; the form
   event hook is the real ref seam. *)
type inbox_item = {
  id : string;
  session_id : string;
  kind : string;
  payload : Json.t;
  mutable delivery : string;
  time_created : int64;
  admitted_after : int;
  enqueued_seq : int;
  mutable wake_on_restart : bool;
}

type form_entry = {
  form_id : string;
  session_id : string;
  title : string;
  metadata : Json.t option;
  fields : Json.t list;
  mutable state : Json.t;
}

type state = { state_id : string; inbox : inbox_item list ref }

let make_state state_id = { state_id; inbox = ref [] }

let form_info_json entry =
  Json.Object
    ([ ("id", Json.String entry.form_id);
       ("sessionID", Json.String entry.session_id);
       ("title", Json.String entry.title) ]
    @ (match entry.metadata with
       | Some metadata -> [ ("metadata", metadata) ]
       | None -> [])
    @ [ ("fields", Json.Array entry.fields) ])

let inbox_list state session_id =
  let result =
    List.filter (fun (item : inbox_item) -> item.session_id = session_id)
      !(state.inbox)
  in
  Host_log.add
    (Printf.sprintf "deep.inbox_list %s %s -> %d" state.state_id session_id
       (List.length result));
  result

let find_inbox state id =
  let result = List.find_opt (fun item -> item.id = id) !(state.inbox) in
  Host_log.add
    (Printf.sprintf "deep.find_inbox %s %s -> %s" state.state_id id
       (match result with
        | None -> "none"
        | Some item -> item.session_id));
  result

type form_event =
  | Form_created of form_entry
  | Form_replied of form_entry * (string * Json.t) list
  | Form_cancelled of form_entry

let form_event_hook : (form_event -> unit) ref = ref (fun _ -> ())

let set_form_event_hook hook =
  Host_log.add "hook form";
  form_event_hook := hook

let emit_form_event event = try !form_event_hook event with _ -> ()
