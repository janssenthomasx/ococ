(* Verbatim copy of lib/session.ml. *)
(* Session aligned with opencode packages/schema/src/session.ts
   (Session.Info), location.ts (Location.Ref), session-fork.ts,
   session-revert.ts, token-usage.ts and money.ts. *)

type location = { directory : string; workspaceID : string option }

type fork = {
  sessionID : string;
  boundary_type : string; (* before | through *)
  boundary_messageID : string;
}

type revert = {
  messageID : string;
  partID : string option;
  snapshot : string option;
  files : Json.t list option;
}

type tokens = {
  input : int;
  output : int;
  reasoning : int;
  cache_read : int;
  cache_write : int;
}

let zero_tokens =
  { input = 0; output = 0; reasoning = 0; cache_read = 0; cache_write = 0 }

type t = {
  id : string;
  parentID : string option;
  mutable fork : fork option;
  mutable projectID : string;
  mutable agent : string option;
  mutable model : Message.model_ref option;
  mutable cost : float;
  mutable tokens : tokens;
  mutable outcome : string option; (* succeeded | failed | interrupted *)
  mutable title : string option;
  mutable location : location;
  mutable subpath : string option;
  mutable metadata : (string * Json.t) list option;
  mutable permissions : Json.t option;
  mutable revert : revert option;
  time_created : int64;
  mutable time_updated : int64;
  mutable time_busy : int64 option;
  mutable time_idle : int64 option;
  mutable time_viewed : int64 option;
  mutable time_archived : int64 option;
  mutable messages_rev : Message.t list;
  mutable history_cache : (Message.t list * Message.t list) option;
}

(* core/src/agent.ts: defaultID = "build" *)
let default_agent = "build"

(* schema/src/project-id.ts: Project.ID.global *)
let global_project_id = "global"

let create ?parentID ?fork ?(projectID = global_project_id) ?agent ?model
    ?(cost = 0.) ?(tokens = zero_tokens) ?outcome ?title
    ?(location = { directory = Sys.getcwd (); workspaceID = None }) ?subpath
    ?metadata ?permissions ?revert ?time_created ?time_updated ?time_busy
    ?time_idle ?time_viewed ?time_archived id =
  let now = Message.now_ms () in
  {
    id;
    parentID;
    fork;
    projectID;
    agent;
    model;
    cost;
    tokens;
    outcome;
    title;
    location;
    subpath;
    metadata;
    permissions;
    revert;
    time_created = Option.value time_created ~default:now;
    time_updated = Option.value time_updated ~default:now;
    time_busy;
    time_idle;
    time_viewed;
    time_archived;
    messages_rev = [];
    history_cache = None;
  }

let create_new ?parentID ?fork ?projectID ?agent ?model ?cost ?tokens
    ?outcome ?title ?location ?subpath ?metadata ?permissions ?revert () =
  create ?parentID ?fork ?projectID ?agent ?model ?cost ?tokens ?outcome
    ?title ?location ?subpath ?metadata ?permissions ?revert
    (Message.create_session_id ())

let id session = session.id

(* session/cwd-store.ts: the session cwd lives in metadata under
   $opencode_experimental_cwd as an Environment.Place
   {absolute, environment:{id}}; public metadata strips it. *)
let cwd_metadata_key = "$opencode_experimental_cwd"

let cwd session =
  match session.metadata with
  | Some fields -> (
      match List.assoc_opt cwd_metadata_key fields with
      | Some (Json.Object place) -> (
          match
            ( List.assoc_opt "absolute" place,
              List.assoc_opt "environment" place )
          with
          | Some (Json.String absolute), Some (Json.Object env) -> (
              match List.assoc_opt "id" env with
              | Some (Json.String id) -> Some (absolute, id)
              | _ -> None)
          | _ -> None)
      | _ -> None)
  | None -> None

let set_cwd session place =
  let clean =
    match session.metadata with
    | Some fields ->
        List.filter (fun (key, _) -> key <> cwd_metadata_key) fields
    | None -> []
  in
  let fields =
    match place with
    | None -> clean
    | Some (absolute, environment_id) ->
        clean
        @ [
            ( cwd_metadata_key,
              Json.Object
                [
                  ("absolute", Json.String absolute);
                  ( "environment",
                    Json.Object [ ("id", Json.String environment_id) ] );
                ] );
          ]
  in
  session.metadata <- (if fields = [] then None else Some fields)

let public_metadata session =
  match session.metadata with
  | Some fields -> (
      match
        List.filter (fun (key, _) -> key <> cwd_metadata_key) fields
      with
      | [] -> None
      | fields -> Some fields)
  | None -> None

(* util/session-title-fallback.ts isExactRootFallback: no title, or
   exactly "New session - <created as ISO8601 UTC with millis>".
   A user title merely starting with that prefix is a real title. *)
let is_exact_root_fallback session =
  match session.title with
  | None -> true
  | Some title ->
      let tm = Unix.gmtime (Int64.to_float session.time_created /. 1000.) in
      let fallback =
        Printf.sprintf "New session - %04d-%02d-%02dT%02d:%02d:%02d.%03dZ"
          (tm.tm_year + 1900) (tm.tm_mon + 1) tm.tm_mday tm.tm_hour
          tm.tm_min tm.tm_sec
          (Int64.to_int (Int64.rem session.time_created 1000L))
      in
      title = fallback

let touch session = session.time_updated <- Message.now_ms ()

(* Idempotent by message id: the same admitted prompt can reach
   history through more than one path (inbox promote at a step
   boundary, dequeue admit at settle, a wake drain beside the
   TUI drive, settle persist + reload). Re-adding an id already
   in history replaces it in place instead of duplicating the
   row (user prompt sent twice, 0.1.57). *)
let add_message session message =
  let id = Message.id message in
  if
    List.exists
      (fun existing -> Message.id existing = id)
      session.messages_rev
  then
    session.messages_rev <-
      List.map
        (fun existing ->
          if Message.id existing = id then message else existing)
        session.messages_rev
  else session.messages_rev <- message :: session.messages_rev;
  touch session;
  message

let replace_message session message =
  let id = Message.id message in
  session.messages_rev <-
    List.map
      (fun existing -> if Message.id existing = id then message else existing)
      session.messages_rev;
  touch session;
  message

(* session.switchModel: unchanged selection is a no-op; a change
   lands a model-switched message (Switched variant/model line)
   before the prompt that commits it. First selection on a fresh
   session only records the model. *)
let switch_model session (model : Message.model_ref) =
  let norm variant = Option.value variant ~default:"default" in
  match session.model with
  | Some current
    when current.providerID = model.providerID && current.id = model.id
         && norm current.variant = norm model.variant ->
      false
  | previous ->
      session.model <- Some model;
      (match previous with
       | Some _ ->
           ignore
             (add_message session
                (Message.model_selected ?previous model))
       | None -> touch session);
      true

let add_user ?id ?time_created session text =
  ignore (add_message session (Message.user ?id ?time_created text))

let add_system session text =
  ignore (add_message session (Message.system text))

(* Turn failure record (session-message.ts Assistant.error + Idle
   outcome "failed"): an assistant message carrying the error,
   then the idle marker. Not a system message. *)
let record_turn_failure ?agent ?model ?error session message =
  let agent =
    match agent with
    | Some agent -> agent
    | None -> Option.value session.agent ~default:default_agent
  in
  let model =
    match model with
    | Some model -> model
    | None ->
        Option.value session.model
          ~default:{ Message.id = ""; providerID = ""; variant = None }
  in
  let error =
    match error with
    | Some error -> error
    | None -> Message.error_of_message message
  in
  ignore
    (add_message session
       (Message.assistant ~agent ~model ~finish:"error" ~error
          ~time_completed:(Message.now_ms ()) []));
  let outcome = if error.type_ = "aborted" then "interrupted" else "failed" in
  ignore (add_message session (Message.idle ~error outcome));
  (* session-view execution terminal: idle advances strictly. *)
  let now = Message.now_ms () in
  session.time_idle <-
    Some
      (match session.time_idle with
       | Some previous when previous >= now -> Int64.add previous 1L
       | _ -> now);
  session.outcome <- Some outcome

let add_assistant ?agent ?model session text =
  let agent =
    match agent with
    | Some agent -> agent
    | None -> Option.value session.agent ~default:default_agent
  in
  let model =
    match model with
    | Some model -> model
    | None ->
        Option.value session.model
          ~default:{ Message.id = ""; providerID = ""; variant = None }
  in
  ignore
    (add_message session
       (Message.assistant_text ~agent ~model
          ~time_completed:(Message.now_ms ()) text))

let history session =
  match session.history_cache with
  | Some (rev, cached) when rev == session.messages_rev -> cached
  | _ ->
      let cached = List.rev session.messages_rev in
      session.history_cache <- Some (session.messages_rev, cached);
      cached

let count session = List.length session.messages_rev

let clear session =
  session.messages_rev <- [];
  touch session

(* --- Session.Info JSON (schema field order) --- *)

let opt name value fields =
  match value with None -> fields | Some v -> fields @ [ (name, v) ]

let int64_json value = Json.Number (Int64.to_string value)

(* session/info.ts fromRow: variant defaults to "default" in Info *)
let model_json (ref : Message.model_ref) =
  Json.Object
    [
      ("id", Json.String ref.id);
      ("providerID", Json.String ref.providerID);
      ("variant", Json.String (Option.value ref.variant ~default:"default"));
    ]

let fork_json fork =
  Json.Object
    [
      ("sessionID", Json.String fork.sessionID);
      ( "boundary",
        Json.Object
          [
            ("type", Json.String fork.boundary_type);
            ("messageID", Json.String fork.boundary_messageID);
          ] );
    ]

let revert_json revert =
  Json.Object
    ([ ("messageID", Json.String revert.messageID) ]
    |> opt "partID" (Option.map (fun v -> Json.String v) revert.partID)
    |> opt "snapshot" (Option.map (fun v -> Json.String v) revert.snapshot)
    |> opt "files" (Option.map (fun v -> Json.Array v) revert.files))

let tokens_json tokens =
  Json.Object
    [
      ("input", Json.Number (string_of_int tokens.input));
      ("output", Json.Number (string_of_int tokens.output));
      ("reasoning", Json.Number (string_of_int tokens.reasoning));
      ( "cache",
        Json.Object
          [
            ("read", Json.Number (string_of_int tokens.cache_read));
            ("write", Json.Number (string_of_int tokens.cache_write));
          ] );
    ]

let cost_json cost =
  Json.Number
    (if Float.is_integer cost then Printf.sprintf "%.0f" cost
     else Printf.sprintf "%g" cost)

let info_json ?project_id ?directory session =
  let fields = [ ("id", Json.String session.id) ] in
  let fields =
    opt "parentID"
      (Option.map (fun v -> Json.String v) session.parentID)
      fields
  in
  let fields = opt "fork" (Option.map fork_json session.fork) fields in
  let fields =
    fields
    @ [
        ( "projectID",
          Json.String (Option.value project_id ~default:session.projectID) );
      ]
  in
  let fields =
    opt "agent" (Option.map (fun v -> Json.String v) session.agent) fields
  in
  let fields = opt "model" (Option.map model_json session.model) fields in
  (* Info.tokens aggregates assistant usage (session.ts); the
     stored column is only a fallback for imported sessions whose
     messages carry no usage. *)
  let aggregated =
    List.fold_left
      (fun acc message ->
        match message with
        | Message.Assistant { tokens = Some tokens; _ } ->
            {
              input = acc.input + int_of_float tokens.input;
              output = acc.output + int_of_float tokens.output;
              reasoning = acc.reasoning + int_of_float tokens.reasoning;
              cache_read = acc.cache_read + int_of_float tokens.cache_read;
              cache_write =
                acc.cache_write + int_of_float tokens.cache_write;
            }
        | _ -> acc)
      zero_tokens session.messages_rev
  in
  let tokens =
    if aggregated = zero_tokens then session.tokens else aggregated
  in
  let fields =
    fields
    @ [ ("cost", cost_json session.cost); ("tokens", tokens_json tokens) ]
  in
  let fields =
    opt "outcome" (Option.map (fun v -> Json.String v) session.outcome) fields
  in
  let time =
    [ ("created", int64_json session.time_created);
      ("updated", int64_json session.time_updated) ]
    |> opt "busy" (Option.map int64_json session.time_busy)
    |> opt "idle" (Option.map int64_json session.time_idle)
    |> opt "viewed" (Option.map int64_json session.time_viewed)
    |> opt "archived" (Option.map int64_json session.time_archived)
  in
  let fields = fields @ [ ("time", Json.Object time) ] in
  let fields =
    opt "title" (Option.map (fun v -> Json.String v) session.title) fields
  in
  (* Wire order is PublicSessionInfo (protocol/src/groups/session.ts):
     Session.Info fields with location omitted, then location
     appended last: ..., time, title, subpath, metadata,
     permissions, revert, location (dual-serve v2.5.1, par114). *)
  let fields =
    (* Info omits the empty (root) subpath; created carries "". *)
    opt "subpath"
      (match session.subpath with
      | Some subpath when subpath <> "" -> Some (Json.String subpath)
      | _ -> None)
      fields
  in
  let fields =
    opt "metadata"
      (Option.map (fun v -> Json.Object v) (public_metadata session))
      fields
  in
  let fields = opt "permissions" session.permissions fields in
  let fields = opt "revert" (Option.map revert_json session.revert) fields in
  let location =
    [ ( "directory",
        Json.String
          (Option.value directory ~default:session.location.directory) ) ]
    |> opt "workspaceID"
         (Option.map (fun v -> Json.String v) session.location.workspaceID)
  in
  Json.Object (fields @ [ ("location", Json.Object location) ])
