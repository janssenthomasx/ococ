type t = { id : string }
type publisher = t
let make () = { id = "" }
let publish _t ~type_:_ ~data:_ = ()
let session_renamed _t ~session_id:_ ~title:_ = ()
let turn_publisher _t ~session_id:_ ~agent:_ ~model:_ ~assistant_message_id:_ ?credential_id:_ ~costs:_ ~capture_snapshot:_ ~snapshot_files:_ () = { id = "" }
let turn_assistant_message_id _publisher = ""
let turn_begin _publisher ~inbox_ids:_ () = ()
let turn_step_start _publisher ~index:_ = ()
let turn_publish_event _publisher _event = ()
let turn_retry_scheduled _publisher ~attempt:_ ~delay_ms:_ ~error:_ ~fresh_assistant:_ = ()
let turn_finish _publisher ~outcome:_ = ()
let publish_compaction_event _t _event = ()
let inbox_enqueued _t ~location:_ ~session_id:_ ~inbox_id:_ ~item:_ = ()
let instructions_updated _t ~session_id:_ ~delta:_ ~text:_ ~initial:_ = ()
let of_context _ctx _bus = { id = "" }
let serve_fd ~password:_ ~should_stop:_ ~ctx:_ _t _fd = ()
