type t = { id : string }
type summary = { text : string; usage : Session_usage.recorded option }
type native_summary = { native_messages : Message.json list; usage : Session_usage.recorded option }
type event = Compaction_ended of { session_id : string } | Compaction_started of { session_id : string }
type ops = {
  publish : event -> unit;
  persist : Session.t -> unit;
  clear_media : Session.t -> unit;
  settings : Json.t;
  model_of : string -> Message.model_ref option;
  limit_of : Message.model_ref -> Compaction.limit;
  jobs : bool;
  summarize_stream : (session_id:string -> messages:Message.t list -> on_delta:(string -> unit) -> (summary, Session_runner.provider_error * Session_usage.recorded option) result) option;
  native_of : Message.model_ref -> bool;
  native_compact : session_id:string -> messages:Message.t list -> keep:int -> budget:int -> (native_summary, Session_runner.provider_error * Session_usage.recorded option) result;
  cache_ttl_of : Message.model_ref -> string option;
  credential_id_of : Message.model_ref -> string option;
  idle_compaction : bool;
  system_of : string -> string list;
  tools_of : string -> string list;
  output_cap : (string, int) Hashtbl.t;
  retry_hook : session_id:string -> agent:string -> model:Message.model_ref -> attempt:int -> error:Message.error -> body:string option -> delay_ms:int -> int option;
  running_background : unit -> Message.json list;
}
let default_ops ~summarize:_ : ops = {
  publish=(fun _ -> ()); persist=(fun _ -> ()); clear_media=(fun _ -> ());
  settings=Json.Object []; model_of=(fun _ -> None);
  limit_of=(fun _ -> { Compaction.context=0; input=0; output=0 });
  jobs=false; summarize_stream=None; native_of=(fun _ -> false);
  native_compact=(fun ~session_id:_ ~messages:_ ~keep:_ ~budget:_ -> Error (Session_runner.provider_error { Message.type_=""; message=""; status=None; retryAfterMs=None }, None));
  cache_ttl_of=(fun _ -> None); credential_id_of=(fun _ -> None);
  idle_compaction=false; system_of=(fun _ -> []); tools_of=(fun _ -> []);
  output_cap=Hashtbl.create 8;
  retry_hook=(fun ~session_id:_ ~agent:_ ~model:_ ~attempt:_ ~error:_ ~body:_ ~delay_ms:_ -> None);
  running_background=(fun () -> []);
}
let create ~deep:_ ~store:_ ~ops:_ = { id = "" }
let wake _t ~session_id:_ () = ()
type auto_result = Failed of Message.error | Completed of string | Skipped
let auto _t ~session_id:_ = Skipped
let overflow _t ~session_id:_ = Skipped
let precompute _t ~session_id:_ ?idle:_ () = ()
let resume _t ~session_id:_ = false
