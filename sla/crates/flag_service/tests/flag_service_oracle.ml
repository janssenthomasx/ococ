(* Oracle for flag_service.

   Server_seed below is lib/server_seed.ml lines 827-945
   (flag_registry .. resolve_flags) extracted verbatim except
   experimental_of, which is the identity here: oracle entries
   are the per-entry experimental Json values (None for
   Directory / missing), exactly what the original
   experimental_of computes from Config_load.entry. Flag_service
   is lib/flag_service.ml verbatim except its [entries] field
   type (unit -> Json.t option list via the Config_load shim)
   and [make]'s subscribe_updated, which the oracle drives
   directly. Json is lib/json.ml. *)
module Config_load = struct
  type entry = Json.t option
end

module Server_seed = struct
let flag_registry =
  [
    "todo"; "media_blob"; "session_asset"; "artifacts"; "console_watches";
    "model_promotions"; "model_speeds"; "full_codemode"; "codemode_wait";
    "subagent_join"; "codemode_repl"; "codemode_shell_timeout";
    "codemode_agents"; "machines"; "home_memory"; "project_overlay";
    "opencode_api"; "idle_compaction"; "compaction_jobs"; "sqlite_fts";
    "portkey"; "bifrost"; "gateway_discovery"; "identity_status";
    "browser_stream_tunnel"; "rich_media"; "mcp_apps"; "no_project";
    "sidebar_multi_select"; "env_secrets";
  ]

(* v2.5.1 binary reports three UI flags; sidebar_multi_select /
   no_project joined the registry after that build. *)
let flag_ui = [ "full_codemode"; "mcp_apps"; "env_secrets" ]

let flag_opt_in_only =
  [ "todo"; "codemode_wait"; "env_secrets"; "model_speeds";
    "idle_compaction" ]

let flag_local_only = [ "opencode_api" ]

type flag_state = { enabled : bool; source : string }

let resolve_flags ?(getenv = Sys.getenv_opt) ~channel entries =
  let overrides = Option.value (getenv "OPENCODE_FLAGS") ~default:"" in
  let env =
    (* A Map in the original: a repeated key's last entry wins. *)
    String.split_on_char ',' overrides
    |> List.map (fun item ->
           let is_space c =
             c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\x0b'
             || c = '\x0c'
           in
           let len = String.length item in
           let start = ref 0 and stop = ref len in
           while !start < len && is_space item.[!start] do
             incr start
           done;
           while !stop > !start && is_space item.[!stop - 1] do
             decr stop
           done;
           String.sub item !start (!stop - !start))
    |> List.filter (fun item -> item <> "")
    |> List.map (fun item ->
           if item.[0] = '-' then
             (String.sub item 1 (String.length item - 1), false)
           else (item, true))
    |> List.rev
  in
  let all = List.assoc_opt "all" env = Some true in
  let experimental_of entry = entry
  in
  let last_experimental =
    List.fold_left
      (fun acc entry ->
        match experimental_of entry with
        | Some _ as value -> value
        | None -> acc)
      None entries
  in
  let all_flags =
    List.fold_left
      (fun acc entry ->
        match experimental_of entry with
        | Some experimental -> (
            match Json.find "all_flags" experimental with
            | Some (Json.Bool flag) -> flag
            | _ -> acc)
        | None -> acc)
      false entries
  in
  let on_by_default = channel = "local" || channel = "dev" in
  List.map
    (fun key ->
      let state =
        if List.mem key flag_local_only && not on_by_default then
          { enabled = false; source = "default" }
        else
          let opt_in_only = List.mem key flag_opt_in_only in
          let override =
            match List.assoc_opt key env with
            | Some _ as value -> value
            | None -> if all && not opt_in_only then Some true else None
          in
          let configured =
            let from_experimental =
              match last_experimental with
              | Some experimental -> (
                  match Json.find key experimental with
                  | Some (Json.Bool flag) -> Some flag
                  | _ -> None)
              | None -> None
            in
            match from_experimental with
            | Some _ as value -> value
            | None ->
                if all_flags && not opt_in_only then Some true else None
          in
          match override with
          | Some enabled -> { enabled; source = "env" }
          | None -> (
              match configured with
              | Some enabled -> { enabled; source = "config" }
              | None ->
                  { enabled = (not opt_in_only) && on_by_default;
                    source = "default" })
      in
      (key, state))
    flag_registry

end

module Flag_service = struct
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

end

let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" b))
    s;
  Buffer.contents buf

let bool_s b = if b then "true" else "false"

let flags_canon flags =
  String.concat ";"
    (List.map
       (fun (k, st) ->
         k ^ "=" ^ bool_s st.Server_seed.enabled ^ "/" ^ st.Server_seed.source)
       flags)

let resolve_case env channel entries tag =
  Printf.printf "resolve[%s]=%s\n" tag
    (flags_canon
       (Server_seed.resolve_flags
          ~getenv:(fun n -> List.assoc_opt n env)
          ~channel entries))

let obj fields = Json.Object fields
let bool b = Json.Bool b

let () =
  resolve_case [] "local" [] "local-empty";
  resolve_case [] "beta" [] "beta-empty";
  resolve_case [] "dev" [] "dev-empty";
  resolve_case [ ("OPENCODE_FLAGS", "todo,-artifacts") ] "beta" [] "env";
  resolve_case [ ("OPENCODE_FLAGS", "all") ] "beta" [] "env-all";
  resolve_case [ ("OPENCODE_FLAGS", "all,-todo") ] "beta" [] "env-all-minus";
  resolve_case [ ("OPENCODE_FLAGS", " todo , todo ,-todo") ] "local" []
    "env-repeat";
  resolve_case [ ("OPENCODE_FLAGS", "opencode_api") ] "beta" [] "local-only";
  resolve_case [ ("OPENCODE_FLAGS", "opencode_api") ] "local" [] "local-only-on";
  resolve_case [ ("OPENCODE_FLAGS", "") ] "local" [] "env-empty";
  resolve_case [] "beta"
    [ Some (obj [ ("todo", bool true); ("artifacts", bool false) ]) ]
    "config";
  resolve_case [] "beta"
    [
      Some (obj [ ("todo", bool true) ]);
      None;
      Some (obj [ ("artifacts", bool true) ]);
    ]
    "config-last-wins";
  resolve_case [] "beta"
    [ Some (obj [ ("all_flags", bool true); ("todo", bool true) ]) ]
    "config-all-flags";
  resolve_case [ ("OPENCODE_FLAGS", "-todo") ] "beta"
    [ Some (obj [ ("todo", bool true) ]) ]
    "env-beats-config";
  resolve_case [] "beta"
    [ Some (obj [ ("all_flags", bool true) ]); Some (obj []) ]
    "all-flags-earlier";
  resolve_case [] "beta"
    [ Some (obj [ ("todo", Json.String "yes") ]) ]
    "config-nonbool";
  (* Service: entries change between the initial read and the
     gap-closing refresh, then again on config.updated. *)
  let entries_ref = ref [ Some (obj [ ("todo", bool true) ]) ] in
  let calls = ref 0 in
  let entries () =
    incr calls;
    if !calls = 1 then [] else !entries_ref
  in
  let updated_cb = ref (fun () -> ()) in
  let svc =
    Flag_service.make ~entries ~channel:"beta"
      ~getenv:(fun _ -> None)
      ~subscribe_updated:(fun cb -> updated_cb := cb)
      ()
  in
  Printf.printf "svc_current=%s\n" (flags_canon (Flag_service.current svc));
  Printf.printf "svc_enabled_todo=%s\n"
    (bool_s (Flag_service.enabled svc "todo"));
  Printf.printf "svc_enabled_nope=%s\n"
    (bool_s (Flag_service.enabled svc "nope"));
  let events = ref [] in
  Flag_service.on_changes svc (fun keys -> events := !events @ [ keys ]);
  Flag_service.on_changes svc (fun keys ->
      events := !events @ [ List.map (fun k -> "2:" ^ k) keys ]);
  entries_ref := [ Some (obj [ ("todo", bool false); ("artifacts", bool true) ]) ];
  !updated_cb ();
  Printf.printf "svc_after=%s\n" (flags_canon (Flag_service.current svc));
  Printf.printf "svc_events=%s\n"
    (String.concat "|" (List.map (String.concat ",") !events));
  !updated_cb ();
  Printf.printf "svc_events2=%s\n"
    (String.concat "|" (List.map (String.concat ",") !events));
  Printf.printf "svc_all=%s\n" (flags_canon (Flag_service.all svc));
  (* session-search latch decisions *)
  let starts = ref 0 in
  let entries2 = ref [ Some (obj [ ("sqlite_fts", bool false) ]) ] in
  let updated2 = ref (fun () -> ()) in
  let svc2 =
    Flag_service.make
      ~entries:(fun () -> !entries2)
      ~channel:"beta"
      ~getenv:(fun _ -> None)
      ~subscribe_updated:(fun cb -> updated2 := cb)
      ()
  in
  Flag_service.start_session_search ~flags:svc2
    ~start:(fun () -> incr starts);
  Printf.printf "search_starts0=%d\n" !starts;
  entries2 := [ Some (obj [ ("sqlite_fts", bool true) ]) ];
  !updated2 ();
  Printf.printf "search_starts1=%d\n" !starts;
  !updated2 ();
  Printf.printf "search_starts2=%d\n" !starts;
  Printf.printf "search_id=%s\n" Flag_service.session_search_id;
  (* gated tools + registry *)
  let gated_case flags tag =
    let g = Flag_service.gated_tools_of_flags flags in
    Printf.printf "gated[%s]=reg[%s] direct[%s]\n" tag
      (String.concat "," g.Flag_service.registered)
      (String.concat "," g.Flag_service.direct)
  in
  let st enabled = { Server_seed.enabled; source = "test" } in
  gated_case [] "none";
  gated_case [ ("full_codemode", st true) ] "codemode";
  gated_case
    [ ("artifacts", st true); ("todo", st true); ("full_codemode", st true) ]
    "all-on";
  gated_case [ ("todo", st true) ] "todo-only";
  let snap_case a b tag =
    Printf.printf "snap[%s]=%s\n" tag
      (bool_s (Flag_service.gated_snapshot_changed a b))
  in
  snap_case [] [] "same";
  snap_case [] [ ("todo", st true) ] "todo-flip";
  snap_case [] [ ("media_blob", st true) ] "unwatched-flip";
  snap_case [ ("sqlite_fts", st true) ] [ ("sqlite_fts", st false) ] "fts-off";
  let reg = Flag_service.make_registry [] in
  Printf.printf "reg0_rebuilds=%d\n" (Flag_service.registry_rebuilds reg);
  let r1 = Flag_service.refresh_registry reg [ ("media_blob", st true) ] in
  Printf.printf "reg1=%s rebuilds=%d\n" (bool_s r1)
    (Flag_service.registry_rebuilds reg);
  let r2 = Flag_service.refresh_registry reg [ ("todo", st true) ] in
  Printf.printf "reg2=%s rebuilds=%d gated=%s\n" (bool_s r2)
    (Flag_service.registry_rebuilds reg)
    (String.concat ","
       (Flag_service.registry_gated reg).Flag_service.registered);
  let r3 = Flag_service.refresh_registry reg [ ("todo", st true) ] in
  Printf.printf "reg3=%s rebuilds=%d\n" (bool_s r3)
    (Flag_service.registry_rebuilds reg)
