(* Compaction_exec stub: event type. *)
type event =
  | Inbox_delivered of { session_id : string; inbox_id : string }
  | Compaction_started of {
      session_id : string;
      reason : string;
      input_id : string option;
    }
  | Compaction_delta of { session_id : string; text : string }
  | Compaction_ended of {
      session_id : string;
      reason : string;
      summary : string;
      model : Message.model_ref option;
      credential_id : string option;
      native_messages : Message.json list option;
      cost : float option;
      tokens : Message.tokens option;
    }
  | Compaction_failed of {
      session_id : string;
      reason : string;
      input_id : string option;
      error : Message.error;
    }
