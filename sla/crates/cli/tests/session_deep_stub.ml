type state = { mutable next : int; mutable items : inbox_item list }
and inbox_item = { id : string; session_id : string; kind : string; delivery : string; payload : Json.t; directory : string }
let make_state () = { next=0; items=[] }
type location = { directory : string; workspace_id : string option; project_id : string; subpath : string option }
let inbox_item_json item = Json.Object [("id", Json.String item.id); ("sessionID", Json.String item.session_id); ("type", Json.String item.kind); ("payload", item.payload); ("delivery", Json.String item.delivery)]
let active_sessions _state = []
let is_active _state _id = false
let inbox_list state session_id = List.filter (fun item -> item.session_id = session_id) state.items
let find_inbox state id = List.find_opt (fun item -> item.id = id) state.items
let cancel_inbox _state ~session_id:_ ~inbox_id:_ = ()
let change_delivery _state ~session_id:_ ~inbox_id:_ ~delivery:_ = Ok ()
let admit state ~session_id ~id ~kind ~payload ~delivery ~admitted_after:_ =
  let item = { id; session_id; kind; delivery; payload; directory="" } in
  state.items <- state.items @ [item]; item
type compaction_result = Compaction_admitted of inbox_item | Compaction_conflict of string | Compaction_session_not_found
let admit_compaction state _store ~session_id ?id ~delivery () =
  let item = admit state ~session_id ~id:(Option.value id ~default:"compact_1") ~kind:"compaction" ~payload:Json.Null ~delivery ~admitted_after:0 in
  Compaction_admitted item
let apply_move _state ~session_id:_ _destination = ()
type revert_error = Revert_busy | Revert_message_not_found of string
type revert = { message_id : string }
let clear_revert _state _store ~session_id:_ = Ok ()
let commit_revert _state _store ~session_id:_ = Ok ()
let stage_revert _state _store ~session_id:_ ~message_id ~files:_ () = Ok { message_id }
let revert_of _state _id = None
let revert_json revert = Json.Object [("messageID", Json.String revert.message_id)]
let snapshot_of _state = None
type fork_error = Fork_message_not_found of string | Fork_empty
let fork _state _store ~session_id:_ ~before:_ ~default_location:_ = Error `Session_not_found
let fork_of _state _id = None
type form_entry = { id : string; form_id : string; session_id : string; title : string; state : Json.t }
let form_list _state ?session_id:_ () = []
let form_get _state _id : form_entry option = None
type form_error = Form_already_exists of string | Form_invalid of string | Form_not_found | Form_already_settled | Form_invalid_answer of string
let form_create _state ~id ~session_id ~title ~metadata:_ ~fields:_ = Ok { id=Option.value id ~default:"form_1"; form_id=Option.value id ~default:"form_1"; session_id; title; state=Json.Object [] }
let form_reply _state ~id:_ ~answer:_ = Ok ()
let form_cancel _state ~id:_ ~message:_ = Ok ()
let form_info_json entry = Json.Object [("id", Json.String entry.id); ("sessionID", Json.String entry.session_id); ("title", Json.String entry.title)]
let form_detail_json entry = form_info_json entry
let find_git_root _dir = None
let location_of _state _id = None
let move_payload destination = Json.Object [("directory", Json.String destination.directory)]
let normalize_path path = path
type destination_error = Destination_not_found of string | Destination_not_directory of string
let resolve_destination ~session_directory:_ ~home:_ directory = Ok { directory; workspace_id=None; project_id=""; subpath=None }
let subpath_of_directory _directory = ""
let fork_title title = title
let is_settled _message = true
let copy_message _id message = message
let repl_fork _db ~source_id:_ ~target_id:_ ~through_seq:_ = ()
let attach_db _state _db = ()
let attach_snapshot _state _snapshot = ()
let repl_forget_hook = ref (fun (_id:string) -> ())
let repl_cancel_hook = ref (fun (_id:string) -> ())
let admit_at state ~time_created:_ ~session_id ~id ~kind ~payload ~delivery ~admitted_after = admit state ~session_id ~id ~kind ~payload ~delivery ~admitted_after
let mark_active _state _id _active = ()
let promote_inbox ?reach:_ _state _session = 0
let remove_inbox _state _id = ()

let cancel_inbox _state ~session_id:_ ~inbox_id:_ = ()
let change_delivery _state ~session_id:_ ~inbox_id:_ ~delivery:_ = Ok ()
