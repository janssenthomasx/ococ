(* Real flag registry + resolve_flags (copied semantics). *)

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

let flag_opt_in_only =
  [ "todo"; "codemode_wait"; "env_secrets"; "model_speeds"; "idle_compaction" ]

let flag_local_only = [ "opencode_api" ]

type flag_state = { enabled : bool; source : string }

let resolve_flags ?(getenv = Sys.getenv_opt) ~channel entries =
  let overrides = Option.value (getenv "OPENCODE_FLAGS") ~default:"" in
  let env =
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
  let experimental_of entry =
    match entry with
    | Config_load.Document { info; _ } ->
        List.assoc_opt "experimental" info.Config.extra
    | Config_load.Integration { info; _ } ->
        List.assoc_opt "experimental" info.Config.extra
    | Config_load.Wellknown { info; _ } ->
        List.assoc_opt "experimental" info.Config.extra
    | Config_load.Directory _ -> None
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
                  {
                    enabled = (not opt_in_only) && on_by_default;
                    source = "default";
                  })
      in
      (key, state))
    flag_registry
