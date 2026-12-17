(* flag.ts (Flag service) + config/plugin/session-search.ts.
   Resolution itself is flag/resolve.ts, already ported as
   Server_seed.resolve_flags; this is the live service around it:
   current state, a changes feed carrying only the keys whose
   enabled value flipped, and [enabled] resolving fresh entries.
   The original subscribes to config.updated on a forked fiber and
   refreshes once more to close the gap between the initial read
   and subscribing; callbacks here are registered synchronously in
   the same order. *)

type t = {
  entries : unit -> Config_load.entry list;
  channel : string;
  getenv : string -> string option;
  mutable current : (string * Server_seed.flag_state) list;
  mutable subscribers : (string list -> unit) list;
}

let resolve t =
  Server_seed.resolve_flags ~getenv:t.getenv ~channel:t.channel (t.entries ())

let refresh t =
  let next = resolve t in
  let changed =
    List.filter_map
      (fun (key, state) ->
        match List.assoc_opt key t.current with
        | Some previous
          when previous.Server_seed.enabled <> state.Server_seed.enabled ->
            Some key
        | _ -> None)
      next
  in
  t.current <- next;
  if changed <> [] then
    List.iter (fun subscriber -> subscriber changed) t.subscribers

let make ~entries ~channel ?(getenv = Sys.getenv_opt) ~subscribe_updated () =
  let t =
    {
      entries;
      channel;
      getenv;
      current = [];
      subscribers = [];
    }
  in
  t.current <- resolve t;
  subscribe_updated (fun () -> refresh t);
  (* Close the gap between the initial read and subscribing. *)
  refresh t;
  t

let current t = t.current

let all t = resolve t

let enabled t key =
  match List.assoc_opt key (resolve t) with
  | Some state -> state.Server_seed.enabled
  | None -> false

let on_changes t subscriber = t.subscribers <- t.subscribers @ [ subscriber ]

(* --- config/plugin/session-search.ts --- *)

let session_search_id = "opencode.config.session-search"

(* Starts the session search build once this location has the
   sqlite_fts flag on. [start] is SessionSearchBuild.start, whose
   latch makes later calls do nothing; the changes feed only
   carries sqlite_fts when its enabled value actually flips, so a
   repeated config.updated does not restart it. *)
let start_session_search ~flags ~start =
  let apply () = if enabled flags "sqlite_fts" then start () in
  on_changes flags (fun keys ->
      if List.mem "sqlite_fts" keys then apply ());
  apply ()

(* --- plugin/internal.ts flag-gated built-in tools ---
   Dev/local channels turn flagged tools on with no config, todo
   stays opt-in only. Direct (model-visible) tools hide shell
   under full Code Mode and websearch likewise; cancel stays
   top-level. A config edit rebuilds the gated set once per
   changed flag snapshot; unrelated edits rebuild nothing. *)

type gated_tools = {
  registered : string list;
  direct : string list;
}

let gated_tools_of_flags flags =
  let enabled key =
    match List.assoc_opt key flags with
    | Some state -> state.Server_seed.enabled
    | None -> false
  in
  let full_codemode = enabled "full_codemode" in
  let registered =
    [ "shell"; "opencode_session_interrupt" ]
    @ (if enabled "artifacts" then [ "opencode_artifact_create" ] else [])
    @ (if enabled "todo" then [ "todowrite" ] else [])
    @ (if full_codemode then [ "cancel" ] else [])
    @ [ "websearch"; "generate_image"; "generate_video"; "automation" ]
  in
  let direct =
    List.filter
      (fun name ->
        name <> "opencode_session_interrupt"
        && name <> "generate_image" && name <> "generate_video"
        && name <> "automation"
        && not (full_codemode && (name = "shell" || name = "websearch")))
      registered
  in
  { registered; direct }

(* One rebuild per changed snapshot: returns the new snapshot and
   whether the gated tools must rebuild. *)
let gated_snapshot_changed previous next =
  let keys =
    [
      "todo";
      "artifacts";
      "full_codemode";
      "codemode_wait";
      "env_secrets";
      "sqlite_fts";
      "machines";
      "home_memory";
      "project_overlay";
      "opencode_api";
    ]
  in
  List.exists
    (fun key ->
      let value flags =
        match List.assoc_opt key flags with
        | Some state -> state.Server_seed.enabled
        | None -> false
      in
      value previous <> value next)
    keys

(* Tool registry over the gated snapshot (plugin/internal.ts):
   the gated set rebuilds once per changed flag snapshot;
   unrelated config edits keep the registered set and do not
   count as a rebuild. *)
type registry = {
  mutable snapshot : (string * Server_seed.flag_state) list;
  mutable gated : gated_tools;
  mutable rebuilds : int;
}

let make_registry flags =
  { snapshot = flags; gated = gated_tools_of_flags flags; rebuilds = 1 }

let refresh_registry registry flags =
  if gated_snapshot_changed registry.snapshot flags then begin
    registry.snapshot <- flags;
    registry.gated <- gated_tools_of_flags flags;
    registry.rebuilds <- registry.rebuilds + 1;
    true
  end
  else begin
    registry.snapshot <- flags;
    false
  end

let registry_gated registry = registry.gated
let registry_rebuilds registry = registry.rebuilds
