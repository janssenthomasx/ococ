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
