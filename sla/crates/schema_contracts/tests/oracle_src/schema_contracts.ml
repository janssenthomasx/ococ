(* Pure schema contract decisions from packages/schema/src, ported
   alongside packages/schema/test. JSON in, JSON out; no IO. *)

let field name json = Json.find name json
let string_field name json =
  match field name json with Some (Json.String s) -> Some s | _ -> None

let has_non_space s =
  let rec go i =
    i < String.length s
    && (match s.[i] with ' ' | '\t' | '\n' | '\r' -> go (i + 1) | _ -> true)
  in
  go 0

(* --- agent.ts Agent.Color: arbitrary string at the public boundary.
   (Config agent colors are the hex-restricted schema in
   config/agent.ts; see Config.valid_color.) --- *)
let agent_color_encode color = color

(* --- automation.ts --- *)

(* model pattern ^[^/#]+/[^#]+(?:#[^#]+)?$ *)
let automation_model_valid model =
  match Model_ref.parse model with Ok _ -> true | Error _ -> false

type automation_target =
  | Session_target of string
  | Subagent_target of { subagent : string; model : string option }

let automation_target_decode json =
  match json with
  | Json.Object fields ->
      let keys = List.map fst fields in
      let only allowed = List.for_all (fun k -> List.mem k allowed) keys in
      (match (string_field "session" json, string_field "subagent" json) with
       | Some session, None ->
           if only [ "session" ] && session <> "" then
             Ok (Session_target session)
           else Error "invalid automation target"
       | None, Some subagent ->
           if not (only [ "subagent"; "model" ]) || subagent = "" then
             Error "invalid automation target"
           else
             (match field "model" json with
              | None -> Ok (Subagent_target { subagent; model = None })
              | Some (Json.String model) when automation_model_valid model ->
                  Ok (Subagent_target { subagent; model = Some model })
              | Some _ -> Error "invalid automation target model")
       | _ -> Error "invalid automation target")
  | _ -> Error "invalid automation target"

let automation_target_encode = function
  | Session_target session -> Json.Object [ ("session", Json.String session) ]
  | Subagent_target { subagent; model } ->
      Json.Object
        ([ ("subagent", Json.String subagent) ]
        @ (match model with
           | Some model -> [ ("model", Json.String model) ]
           | None -> []))

(* Trigger.Event round-trip: args omitted when absent. *)
let automation_trigger_encode json =
  match json with
  | Json.Object fields ->
      Json.Object (List.filter (fun (_, v) -> v <> Json.Null) fields)
  | other -> other

let automation_trigger_decode json =
  match (string_field "type" json, json) with
  | Some "event", Json.Object _ -> (
      match (string_field "server" json, string_field "event" json) with
      | Some server, Some event when server <> "" && event <> "" -> (
          match field "args" json with
          | None | Some (Json.Object _) -> Ok json
          | Some _ -> Error "invalid automation trigger args")
      | _ -> Error "invalid automation trigger")
  | Some ("at" | "every" | "cron"), Json.Object _ -> Ok json
  | _ -> Error "invalid automation trigger"

(* decodeCodeResult: NullOr(CodeResult) with onExcessProperty error. *)
let automation_code_result_decode json =
  let invalid = Error "invalid automation code result" in
  match json with
  | Json.Null -> Ok json
  | Json.Object fields ->
      let keys = List.map fst fields in
      if not (List.for_all (fun k -> List.mem k [ "state"; "done"; "send" ]) keys)
      then invalid
      else
        let done_ok =
          match field "done" json with
          | None | Some (Json.Bool _) -> true
          | Some _ -> false
        in
        let send_ok =
          match field "send" json with
          | None -> true
          | Some (Json.Object send_fields) ->
              let send_keys = List.map fst send_fields in
              List.for_all (fun k -> List.mem k [ "prompt"; "to" ]) send_keys
              &&
              (match string_field "prompt" (Json.Object send_fields) with
               | Some prompt -> has_non_space prompt
               | None -> false)
              &&
              (match field "to" (Json.Object send_fields) with
               | None -> true
               | Some (Json.Object to_fields) ->
                   let to_keys = List.map fst to_fields in
                   List.for_all (fun k -> List.mem k [ "subagent"; "model" ])
                     to_keys
                   &&
                   (match string_field "subagent" (Json.Object to_fields) with
                    | Some subagent -> has_non_space subagent
                    | None -> false)
                   &&
                   (match field "model" (Json.Object to_fields) with
                    | None -> true
                    | Some (Json.String model) -> automation_model_valid model
                    | Some _ -> false)
               | Some _ -> false)
          | Some _ -> false
        in
        if done_ok && send_ok then Ok json else invalid
  | _ -> invalid

(* --- token-usage.ts --- *)

type token_usage = {
  input : float;
  output : float;
  reasoning : float;
  cache_read : float;
  cache_write : float;
}

let token_usage_total u =
  u.input +. u.output +. u.reasoning +. u.cache_read +. u.cache_write

(* --- workspace-id.ts: ^wrk_[A-Za-z0-9_-]+$ --- *)
let is_workspace_id s =
  let n = String.length s in
  n > 4
  && String.sub s 0 4 = "wrk_"
  &&
  let rec go i =
    i >= n
    ||
    (match s.[i] with
     | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | '-' -> go (i + 1)
     | _ -> false)
  in
  go 4

let workspace_id_create () = "wrk_" ^ Message.Identifier.ascending ()

(* --- vcs.ts --- *)
let vcs_base_sources = [ "reflog"; "default" ]
let vcs_modes = [ "working"; "branch"; "committed" ]

let vcs_base_decode json =
  match
    (string_field "name" json, string_field "ref" json, string_field "source" json)
  with
  | Some _, Some _, Some source when List.mem source vcs_base_sources -> Ok json
  | _ -> Error "invalid vcs base"

let vcs_mode_decode = function
  | Json.String mode when List.mem mode vcs_modes -> Ok mode
  | _ -> Error "invalid vcs mode"

(* --- worktree.ts --- *)
let worktree_create_input_decode json =
  match string_field "projectID" json with
  | None -> Error "worktree create requires projectID"
  | Some _ ->
      let fields =
        match json with Json.Object fields -> fields | _ -> []
      in
      if List.mem_assoc "strategy" fields || List.mem_assoc "location" fields
      then Error "worktree strategy is configuration-owned"
      else Ok json

let worktree_remove_input_decode json =
  match (string_field "projectID" json, string_field "directory" json) with
  | Some _, Some _ -> Ok json
  | _ -> Error "worktree remove requires projectID and directory"

let worktree_directory_decode json =
  match (string_field "directory" json, string_field "strategy" json) with
  | Some _, Some _ -> Ok json
  | _ -> Error "invalid worktree directory"

(* OperationError: forceRequired omitted when absent. *)
let worktree_operation_error_encode ~message ?force_required () =
  Json.Object
    ([ ("message", Json.String message) ]
    @ (match force_required with
       | Some value -> [ ("forceRequired", Json.Bool value) ]
       | None -> []))

(* --- session-error.ts: open envelope, future fields dropped --- *)
let session_error_identifier = "Session.StructuredError"

let session_error_decode json =
  match (string_field "type" json, string_field "message" json) with
  | Some type_, Some message ->
      let status =
        match field "status" json with
        | None -> Ok []
        | Some value -> (
            match Json.as_int value with
            | Some n when n >= 100 && n <= 599 ->
                Ok [ ("status", Json.Number (string_of_int n)) ]
            | _ -> Error "invalid session error status")
      in
      let response =
        match field "response" json with
        | None -> Ok []
        | Some response -> (
            match string_field "body" response with
            | Some body ->
                Ok
                  [
                    ( "response",
                      Json.Object [ ("body", Json.String body) ] );
                  ]
            | None -> Error "invalid session error response")
      in
      let retry =
        match field "retryAfterMs" json with
        | None -> Ok []
        | Some value -> (
            match Json.as_int value with
            | Some n when n >= 0 ->
                Ok [ ("retryAfterMs", Json.Number (string_of_int n)) ]
            | _ -> Error "invalid session error retryAfterMs")
      in
      (match (status, response, retry) with
       | Ok status, Ok response, Ok retry ->
           Ok
             (Json.Object
                ([ ("type", Json.String type_); ("message", Json.String message) ]
                @ status @ response @ retry))
       | Error e, _, _ | _, Error e, _ | _, _, Error e -> Error e)
  | _ -> Error "session error requires type and message"

(* llm.ts FinishReason closed set *)
let finish_reasons =
  [ "stop"; "length"; "tool-calls"; "content-filter"; "error"; "unknown" ]

let finish_reason_decode = function
  | Json.String reason when List.mem reason finish_reasons -> Ok reason
  | _ -> Error "invalid finish reason"

(* session-event.ts Step.Failed: finish may only be content-filter *)
let step_failed_decode json =
  match field "finish" json with
  | None -> Ok json
  | Some (Json.String "content-filter") -> Ok json
  | Some _ -> Error "failed step finish must be content-filter"

(* --- model.ts --- *)
let reasoning_field_decode = function
  | Json.String field when field <> "" -> Ok field
  | _ -> Error "invalid reasoning field"

let model_compatibility_fields =
  [
    "reasoningField";
    "requireReasoning";
    "maxTokensField";
    "requireFinishReason";
    "requireAssistantAfterTool";
    "requireSignature";
    "supportsEffortUpdates";
    "supportsThinkingBlockBinding";
  ]

let model_compatibility_decode json =
  match json with
  | Json.Object fields ->
      if
        List.for_all
          (fun (k, _) -> List.mem k model_compatibility_fields)
          fields
      then Ok json
      else Error "unknown model compatibility field"
  | _ -> Error "invalid model compatibility"

(* Provider.Compaction *)
let provider_compaction_decode json =
  match string_field "type" json with
  | Some ("native" | "summary") -> Ok json
  | _ -> Error "invalid provider compaction"

(* Model.Realtime / RealtimeAuth *)
let realtime_auth_values = [ "ephemeral"; "none"; "direct" ]

let model_realtime_decode json =
  match string_field "protocol" json with
  | None -> Error "realtime requires protocol"
  | Some _ -> (
      match field "auth" json with
      | None -> Ok json
      | Some (Json.String auth) when List.mem auth realtime_auth_values ->
          Ok json
      | Some _ -> Error "invalid realtime auth")

(* --- config/policy.ts --- *)
let policy_actions =
  [
    "provider.use";
    "tool.use";
    "experimental.tool.auto";
    "experimental.permission.save";
    "experimental.server.pair";
    "integration.connect";
    "integration.use";
    "mcp.use";
    "skill.use";
    "plugin.use";
    "websearch.use";
  ]

let policy_decode json =
  match
    ( string_field "action" json,
      string_field "resource" json,
      string_field "effect" json )
  with
  | Some action, Some resource, Some effect
    when List.mem action policy_actions && (effect = "allow" || effect = "deny") ->
      let action, resource =
        if action = "integration.use" then
          match String.index_opt resource ':' with
          | Some i -> (
              let prefix = String.sub resource 0 i in
              let rest =
                String.sub resource (i + 1) (String.length resource - i - 1)
              in
              match prefix with
              | "mcp" -> ("mcp.use", rest)
              | "skill" -> ("skill.use", rest)
              | "plugin" -> ("plugin.use", rest)
              | _ -> (action, resource))
          | None -> (action, resource)
        else (action, resource)
      in
      Ok
        (Json.Object
           [
             ("action", Json.String action);
             ("resource", Json.String resource);
             ("effect", Json.String effect);
           ])
  | _ -> Error "invalid policy statement"

let policies_decode json =
  match json with
  | Json.Array items ->
      let rec go acc = function
        | [] -> Ok (Json.Array (List.rev acc))
        | item :: rest -> (
            match policy_decode item with
            | Ok decoded -> go (decoded :: acc) rest
            | Error e -> Error e)
      in
      go [] items
  | _ -> Error "policies must be an array"

(* config.ts worktree: directory-only, non-blank *)
let config_worktree_decode json =
  match string_field "directory" json with
  | Some directory when has_non_space directory -> Ok json
  | _ -> Error "worktree config requires a directory"

(* config.ts websearch: false | {provider} (random is a literal) *)
let config_websearch_decode = function
  | Json.Bool false -> Ok (Json.Bool false)
  | Json.Object _ as json -> (
      match string_field "provider" json with
      | Some provider when provider <> "" -> Ok json
      | _ -> Error "invalid websearch selection")
  | _ -> Error "invalid websearch selection"

(* config/flag.ts: wildcard switches are reserved, not registry keys *)
let flag_wildcard = "all"
let flag_registry_contains name = name <> flag_wildcard && name <> "all_flags"

(* --- event.ts definitions --- *)

type event_definition = {
  type_ : string;
  durable : (string * int) option; (* aggregate, version *)
}

let ephemeral_definition type_ = { type_; durable = None }

let durable_definition type_ ~aggregate ~version =
  { type_; durable = Some (aggregate, version) }

(* inventory() is empty: defining events does not register them *)
let event_inventory () = []

let event_latest definitions =
  List.fold_left
    (fun acc definition ->
      match definition.durable with
      | None -> acc
      | Some (_, version) -> (
          match List.assoc_opt definition.type_ acc with
          | Some existing ->
              let existing_version =
                match existing.durable with Some (_, v) -> v | None -> 0
              in
              if version > existing_version then
                (definition.type_, definition)
                :: List.remove_assoc definition.type_ acc
              else acc
          | None -> (definition.type_, definition) :: acc))
    [] definitions

let event_durable_map definitions =
  List.filter_map
    (fun definition ->
      match definition.durable with
      | Some (_, version) ->
          Some (definition.type_ ^ "." ^ string_of_int version, definition)
      | None -> None)
    definitions

(* event-log.ts Synced marker *)
let event_log_synced_encode ~aggregate_id ?seq () =
  Json.Object
    ([ ("type", Json.String "log.synced"); ("aggregateID", Json.String aggregate_id) ]
    @ (match seq with
       | Some seq -> [ ("seq", Json.Number (string_of_int seq)) ]
       | None -> []))

(* legacy-event.ts / session-v1.ts definitions *)
let legacy_session_event_types =
  [
    "session.created";
    "session.updated";
    "session.deleted";
    "message.updated";
    "message.removed";
    "message.part.updated";
    "message.part.removed";
    "message.part.delta";
    "session.diff";
    "session.error";
  ]

let legacy_transient_event_types =
  [
    "message.part.delta";
    "session.diff";
    "session.error";
    "permission.asked";
    "permission.replied";
    "project.updated";
    "command.executed";
  ]

(* --- mcp.ts resource catalog/content round-trip --- *)
let mcp_resource_catalog_decode json =
  let entries name required =
    match field name json with
    | Some (Json.Array items) ->
        List.for_all
          (fun item ->
            List.for_all
              (fun key -> string_field key item <> None)
              required)
          items
    | _ -> false
  in
  if
    entries "resources" [ "server"; "name"; "uri" ]
    && entries "templates" [ "server"; "name"; "uriTemplate" ]
  then Ok json
  else Error "invalid mcp resource catalog"

let mcp_resource_content_decode json =
  match (string_field "server" json, string_field "uri" json, field "contents" json) with
  | Some _, Some _, Some (Json.Array contents)
    when List.for_all
           (fun item ->
             match string_field "type" item with
             | Some "text" -> string_field "text" item <> None
             | Some "blob" -> string_field "blob" item <> None
             | _ -> false)
           contents ->
      Ok json
  | _ -> Error "invalid mcp resource content"

(* --- go-refusal.ts --- *)

type go_action = { kind : string; url : string }

type go_refusal = {
  workspace : string option;
  reason : string option;
  resumes_at_ms : float option;
  limit_name : string option;
  product : string option;
  source : string option;
  action : go_action option;
  secondary : go_action option;
}

let go_action_kinds =
  [ "renew"; "pay"; "update_payment"; "resume"; "extra_usage"; "upgrade"; "add_balance" ]

let go_console_action json =
  match (string_field "kind" json, string_field "url" json) with
  | Some kind, Some url when List.mem kind go_action_kinds ->
      let prefix = "https://" in
      if
        String.length url > String.length prefix
        && String.sub url 0 (String.length prefix) = prefix
      then
        let rest =
          String.sub url (String.length prefix)
            (String.length url - String.length prefix)
        in
        let authority =
          match String.index_opt rest '/' with
          | Some i -> String.sub rest 0 i
          | None -> rest
        in
        if
          (not (String.contains authority '@'))
          && (authority = "opencode.ai"
              || (String.length authority > 12
                  && String.sub authority (String.length authority - 12) 12
                     = ".opencode.ai"))
        then Some { kind; url }
        else None
      else None
  | _ -> None

let go_workspace_valid workspace =
  let check prefix =
    String.length workspace > String.length prefix
    && String.sub workspace 0 (String.length prefix) = prefix
    &&
    let rec go i =
      i >= String.length workspace
      ||
      (match workspace.[i] with
       | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | '-' -> go (i + 1)
       | _ -> false)
    in
    go (String.length prefix)
  in
  check "org_" || check "wrk_"

(* ISO-8601 UTC instant to epoch ms (Date.parse for the shapes the
   gateway sends, e.g. 2027-01-10T00:00:00.000Z). *)
let parse_iso_ms s =
  try
    if String.length s < 20 then None
    else
      let num start len = int_of_string (String.sub s start len) in
      let year = num 0 4 and month = num 5 2 and day = num 8 2 in
      let hour = num 11 2 and minute = num 14 2 and second = num 17 2 in
      if
        s.[4] <> '-' || s.[7] <> '-' || s.[10] <> 'T' || s.[13] <> ':'
        || s.[16] <> ':'
      then None
      else
        let millis =
          if String.length s > 20 && s.[19] = '.' then
            let digits = ref "" in
            let i = ref 20 in
            while
              !i < String.length s && s.[!i] >= '0' && s.[!i] <= '9'
            do
              digits := !digits ^ String.make 1 s.[!i];
              incr i
            done;
            let d = !digits in
            if d = "" then 0
            else
              int_of_string
                (String.sub (d ^ "000") 0 3)
          else 0
        in
        (* days from civil (Howard Hinnant's algorithm) *)
        let y = if month <= 2 then year - 1 else year in
        let era = (if y >= 0 then y else y - 399) / 400 in
        let yoe = y - (era * 400) in
        let mp = (month + 9) mod 12 in
        let doy = ((153 * mp) + 2) / 5 + day - 1 in
        let doe = (yoe * 365) + (yoe / 4) - (yoe / 100) + doy in
        let days = (era * 146097) + doe - 719468 in
        Some
          (float_of_int
             ((((days * 24 + hour) * 60 + minute) * 60 + second) * 1000
             + millis))
  with _ -> None

let go_refusal_decode body =
  match body with
  | None -> None
  | Some body -> (
      match Json.parse body with
      | Error _ -> None
      | Ok json -> (
          match field "metadata" json with
          | Some (Json.Object _ as metadata) ->
              let lenient_string name = string_field name metadata in
              let reason =
                match lenient_string "reason" with
                | Some r
                  when List.mem r
                         [ "none"; "upcoming"; "lapsed"; "paused"; "ended" ] ->
                    Some r
                | _ -> None
              in
              let source =
                match lenient_string "source" with
                | Some s when List.mem s [ "go_balance"; "balance" ] -> Some s
                | _ -> None
              in
              Some
                {
                  workspace =
                    (match lenient_string "workspace" with
                     | Some w when go_workspace_valid w -> Some w
                     | _ -> None);
                  reason;
                  resumes_at_ms =
                    Option.bind (lenient_string "resumesAt") parse_iso_ms;
                  limit_name = lenient_string "limitName";
                  product = lenient_string "product";
                  source;
                  action =
                    Option.bind (field "action" metadata) go_console_action;
                  secondary =
                    Option.bind (field "secondary" metadata) go_console_action;
                }
          | _ -> None))

let go_plan_name = function
  | Some "go-teams" -> "Go Teams"
  | Some "go-plus" -> "Go Plus"
  | _ -> "Go"

let go_page = function
  | Some workspace -> "https://opencode.ai/console/" ^ workspace ^ "/go"
  | None -> "https://opencode.ai/console/go"
