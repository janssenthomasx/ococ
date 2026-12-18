(* Session command logic mirroring opencode cli session handlers:
   packages/cli/src/commands/handlers/session/{list,delete,export,import}.ts
   and core/src/session/transfer.ts (export/import/sanitize).

   The CLI is a client of the background service; this module is the
   pure command logic over Session_store that the cli wiring calls.
   [entry] carries the caller's project/directory view; Session.t
   itself carries the full Session.Info fields. *)

type format = Table | Json

type entry = {
  session : Session.t;
  project_id : string;
  directory : string;
}

let eol = "\n"

(* --- JSON conversion between Message.json and Json.t --- *)

let rec json_of_message_json = function
  | Message.Null -> Json.Null
  | Message.Bool b -> Json.Bool b
  | Message.Int i -> Json.Number (string_of_int i)
  | Message.Float f ->
      Json.Number
        (if Float.is_integer f then Printf.sprintf "%.0f" f
         else Printf.sprintf "%g" f)
  | Message.String s -> Json.String s
  | Message.Array items -> Json.Array (List.map json_of_message_json items)
  | Message.Object fields ->
      Json.Object
        (List.map (fun (k, v) -> (k, json_of_message_json v)) fields)

let rec message_json_of_json = function
  | Json.Null -> Message.Null
  | Json.Bool b -> Message.Bool b
  | Json.Number raw -> (
      match int_of_string_opt raw with
      | Some i -> Message.Int i
      | None -> Message.Float (float_of_string raw))
  | Json.String s -> Message.String s
  | Json.Array items -> Message.Array (List.map message_json_of_json items)
  | Json.Object fields ->
      Message.Object
        (List.map (fun (k, v) -> (k, message_json_of_json v)) fields)

let opt_field name value fields =
  match value with None -> fields | Some v -> (name, v) :: fields

let int64_json value = Json.Number (Int64.to_string value)

(* --- list --- *)

(* new Date(ms).toLocaleString() in the default en-US locale. *)
let format_updated ms =
  let tm = Unix.localtime (Int64.to_float ms /. 1000.) in
  let hour12 =
    let h = tm.Unix.tm_hour mod 12 in
    if h = 0 then 12 else h
  in
  Printf.sprintf "%d/%d/%d, %d:%02d:%02d %s" (tm.Unix.tm_mon + 1)
    tm.Unix.tm_mday (tm.Unix.tm_year + 1900) hour12 tm.Unix.tm_min
    tm.Unix.tm_sec
    (if tm.Unix.tm_hour < 12 then "AM" else "PM")

let clean_title title =
  String.map
    (fun c -> if c = '\r' || c = '\n' || c = '\t' then ' ' else c)
    title

let list_output format entries =
  match format with
  | Table ->
      if entries = [] then ""
      else
        String.concat eol
          (List.map
             (fun entry ->
               String.concat "\t"
                 [
                   entry.session.Session.id;
                   clean_title
                     (Option.value entry.session.Session.title
                        ~default:"Untitled session");
                   format_updated entry.session.Session.time_updated;
                 ])
             entries)
        ^ eol
  | Json ->
      let items =
        List.map
          (fun entry ->
            Json.Object
              [
                ("id", Json.String entry.session.Session.id);
                ( "title",
                  match entry.session.Session.title with
                  | Some title -> Json.String title
                  | None -> Json.Null );
                ("updated", int64_json entry.session.Session.time_updated);
                ("created", int64_json entry.session.Session.time_created);
                ("projectId", Json.String entry.project_id);
                ("directory", Json.String entry.directory);
              ])
          entries
      in
      Json.to_string_pretty (Json.Array items) ^ eol

(* Top-level sessions in the current project, newest first.
   --max-count/-n defaults to 100, --format defaults to table.
   The pager (less -R -S on a TTY without -n/json) is cli wiring. *)
let list store ~project_id ~directory ?max_count ?(format = Table) () =
  let limit = Option.value max_count ~default:100 in
  Session_store.list store ~parent:Session_store.Root ~limit ()
  |> List.map (fun session -> { session; project_id; directory })
  |> list_output format

(* --- delete --- *)

let delete store session_id =
  match Session_store.remove store session_id with
  | Ok () -> Ok (Printf.sprintf "Session %s deleted%s" session_id eol)
  | Error (Session_store.Not_found id) ->
      Error (Printf.sprintf "Session not found: %s" id)

(* --- export --- *)

let model_json (ref : Message.model_ref) =
  Json.Object
    (opt_field "variant"
       (Option.map (fun v -> Json.String v) ref.variant)
       [ ("id", Json.String ref.id); ("providerID", Json.String ref.providerID) ]
    |> List.rev)

let info_json entry =
  Session.info_json ~project_id:entry.project_id ~directory:entry.directory
    entry.session

(* transfer.ts isSettled: assistant needs time.completed;
   shell/compaction need status <> running. *)
let is_settled = function
  | Message.Assistant m -> m.time_completed <> None
  | Message.Shell m -> m.status <> "running"
  | Message.Compaction m -> (
      match m.status with Message.Compaction_running _ -> false | _ -> true)
  | _ -> true

let redact kind id value =
  if String.trim value = "" then value
  else Printf.sprintf "[redacted:%s:%s]" kind id

let sanitize_metadata kind id = function
  | Some (_ :: _) -> Some [ ("redacted", Message.String (kind ^ ":" ^ id)) ]
  | other -> other

let sanitize_tool_content id = function
  | Message.ToolText t ->
      Message.ToolText { text = redact "tool-output" id t.text }
  | Message.ToolFile f ->
      Message.ToolFile
        {
          f with
          uri = redact "tool-file-uri" id f.uri;
          name =
            Option.map (redact "tool-file-name" id) f.name;
        }

let sanitize_tool_state id = function
  | Message.Streaming s ->
      Message.Streaming { input = redact "tool-input" id s.input }
  | Message.Running _ ->
      Message.Running
        {
          input = [ ("redacted", Message.String ("tool-input:" ^ id)) ];
          metadata = [ ("redacted", Message.String ("tool-metadata:" ^ id)) ];
          data = None;
        }
  | Message.Completed s ->
      Message.Completed
        {
          input = [ ("redacted", Message.String ("tool-input:" ^ id)) ];
          content = List.map (sanitize_tool_content id) s.content;
          metadata =
            Option.map
              (fun _ -> [ ("redacted", Message.String ("tool-metadata:" ^ id)) ])
              s.metadata;
        }
  | Message.Error s ->
      Message.Error
        {
          s with
          input = [ ("redacted", Message.String ("tool-input:" ^ id)) ];
          content =
            Option.map (List.map (sanitize_tool_content id)) s.content;
          metadata =
            Option.map
              (fun _ -> [ ("redacted", Message.String ("tool-metadata:" ^ id)) ])
              s.metadata;
        }

let sanitize_message message =
  let id = Message.id message in
  let meta base =
    {
      base with
      Message.metadata =
        sanitize_metadata "message-metadata" id base.Message.metadata;
    }
  in
  (* transfer.ts sanitizeMessage user attachments: file data is
     emptied and source forced inline; names/descriptions/mentions
     redacted by index. *)
  let redact_field kind index name fields =
    List.map
      (fun (key, value) ->
        if key = name then
          match value with
          | Message.String text ->
              (key, Message.String (redact kind (string_of_int index) text))
          | other -> (key, other)
        else (key, value))
      fields
  in
  let redact_mention index fields =
    List.map
      (fun (key, value) ->
        if key = "mention" then
          match value with
          | Message.Object mention ->
              ( key,
                Message.Object
                  (redact_field "file-mention" index "text" mention) )
          | other -> (key, other)
        else (key, value))
      fields
  in
  let sanitize_items kind items =
    Option.map
      (List.mapi (fun index item ->
           match item with
           | Message.Object fields ->
               let fields =
                 match kind with
                 | `File ->
                     fields
                     |> List.map (fun (key, value) ->
                            if key = "data" then (key, Message.String "")
                            else if key = "source" then
                              ( key,
                                Message.Object
                                  [ ("type", Message.String "inline") ] )
                            else (key, value))
                     |> redact_field "file-name" index "name"
                     |> redact_field "file-description" index "description"
                     |> redact_mention index
                 | `Agent ->
                     fields
                     |> redact_field "agent-name" index "name"
                     |> List.map (fun (key, value) ->
                            if key = "mention" then
                              match value with
                              | Message.Object mention ->
                                  ( key,
                                    Message.Object
                                      (redact_field "agent-mention" index
                                         "text" mention) )
                              | other -> (key, other)
                            else (key, value))
                 | `Skill ->
                     fields
                     |> redact_field "skill-name" index "name"
                     |> redact_field "skill" index "text"
                     |> List.map (fun (key, value) ->
                            if key = "mention" then
                              match value with
                              | Message.Object mention ->
                                  ( key,
                                    Message.Object
                                      (redact_field "skill-mention" index
                                         "text" mention) )
                              | other -> (key, other)
                            else (key, value))
               in
               (* Original always sets data/source on files, even
                  when the stored file had neither. *)
               let fields =
                 if kind = `File then
                   let ensure name value fields =
                     if List.mem_assoc name fields then fields
                     else fields @ [ (name, value) ]
                   in
                   fields
                   |> ensure "data" (Message.String "")
                   |> ensure "source"
                        (Message.Object [ ("type", Message.String "inline") ])
                 else fields
               in
               Message.Object fields
           | other -> other))
      items
  in
  match message with
  | Message.User m ->
      Message.User
        {
          base = meta m.base;
          text = redact "text" id m.text;
          files = sanitize_items `File m.files;
          agents = sanitize_items `Agent m.agents;
          skills = sanitize_items `Skill m.skills;
        }
  | Message.Synthetic m ->
      Message.Synthetic
        {
          base = meta m.base;
          text = redact "synthetic" id m.text;
          description =
            Option.map (redact "synthetic-description" id) m.description;
        }
  | Message.System m ->
      Message.System
        { m with base = meta m.base; text = redact "system" id m.text }
  | Message.Assistant m ->
      Message.Assistant
        {
          m with
          base = meta m.base;
          content =
            List.map
              (function
                | Message.Text t ->
                    Message.Text
                      {
                        text = redact "text" id t.text;
                        native =
                          Option.map
                            (fun _ ->
                              [
                                ( "redacted",
                                  Message.String ("text-native:" ^ id) );
                              ])
                            t.native;
                      }
                | Message.Reasoning r ->
                    Message.Reasoning
                      {
                        r with
                        text = redact "reasoning" id r.text;
                        native =
                          Option.map
                            (fun _ ->
                              [
                                ( "redacted",
                                  Message.String ("reasoning-native:" ^ id) );
                              ])
                            r.native;
                      }
                | Message.Compaction_part c ->
                    Message.Compaction_part
                      { c with
                        encrypted =
                          Option.map (fun _ -> "redacted:" ^ id) c.encrypted;
                        text = Option.map (redact "compaction" id) c.text }
                | Message.Tool t ->
                    Message.Tool
                      {
                        t with
                        native =
                          Option.map
                            (fun _ ->
                              [
                                ( "redacted",
                                  Message.String ("tool-native:" ^ id) );
                              ])
                            t.native;
                        state = sanitize_tool_state id t.state;
                      })
              m.content;
        }
  | Message.AgentSelected m -> Message.AgentSelected { m with base = meta m.base }
  | Message.ModelSelected m -> Message.ModelSelected { m with base = meta m.base }
  | Message.Idle m -> Message.Idle { m with base = meta m.base }
  | Message.Compaction m ->
      Message.Compaction
        {
          m with
          base = meta m.base;
          status =
            (match m.status with
             | Message.Compaction_running { summary } ->
                 Message.Compaction_running
                   { summary = redact "compaction-summary" id summary }
             | Message.Compaction_completed c ->
                 Message.Compaction_completed
                   {
                     c with
                     summary = redact "compaction-summary" id c.summary;
                     native_messages = None;
                     native_extra =
                       (if c.native_messages = None && c.native_extra = []
                        then []
                        else
                          [
                            ( "redacted",
                              Message.String ("compaction-native:" ^ id) );
                          ]);
                   }
             | Message.Compaction_failed _ as status -> status);
        }
  | Message.LocationSwitched m ->
      Message.LocationSwitched { m with base = meta m.base }
  | Message.Skill m ->
      Message.Skill
        { m with base = meta m.base; text = redact "skill" id m.text }
  | Message.Shell m ->
      Message.Shell
        {
          m with
          base = meta m.base;
          command = redact "shell-command" id m.command;
          output =
            Option.map
              (fun (o : Message.shell_output) ->
                { o with output = redact "shell-output" id o.output })
              m.output;
        }

let export entry ?(sanitize = false) () =
  let session = entry.session in
  let messages =
    Session.history session |> List.filter is_settled
    |> if sanitize then List.map sanitize_message else fun x -> x
  in
  let info =
    if not sanitize then info_json entry
    else
      let title =
        Option.map (redact "session-title" session.Session.id) session.title
      in
      let directory =
        "/" ^ redact "session-directory" session.Session.id entry.directory
      in
      let metadata =
        match session.Session.metadata with
        | Some (_ :: _) ->
            Some
              [
                ( "redacted",
                  Json.String ("session-metadata:" ^ session.Session.id) );
              ]
        | other -> other
      in
      let revert =
        Option.map
          (fun (revert : Session.revert) ->
            {
              revert with
              Session.files =
                Option.map
                  (List.mapi (fun index file ->
                       match file with
                       | Json.Object fields ->
                           Json.Object
                             (List.map
                                (fun (key, value) ->
                                  match (key, value) with
                                  | "file", Json.String text ->
                                      ( key,
                                        Json.String
                                          (redact "revert-file"
                                             (string_of_int index) text) )
                                  | "patch", Json.String text ->
                                      ( key,
                                        Json.String
                                          (redact "revert-patch"
                                             (string_of_int index) text) )
                                  | pair -> pair)
                                fields)
                       | other -> other))
                  revert.Session.files;
            })
          session.Session.revert
      in
      info_json
        {
          entry with
          session =
            { session with Session.title = title; metadata; revert };
          directory;
        }
  in
  Json.Object
    [
      ("info", info);
      ( "messages",
        Json.Array
          (List.map
             (fun m -> json_of_message_json (Message_json.to_json m))
             messages) );
    ]
  |> Json.to_string_pretty
  |> fun text -> text ^ eol

(* routes/session/index.tsx formatSessionTranscript: the markdown
   session.copy (thinking=true, tools=true) and session.export
   markdown share. Only user/shell/assistant messages appear;
   assistant content is text, reasoning (_Thinking:_ when
   [thinking]), and tool blocks (Tool/Input headings,
   fenced json, then output: error message, "" while streaming,
   else toolDisplayContent text / file name-or-uri lines). *)
let session_title_fallback (session : Session.t) =
  match session.title with
  | Some title -> title
  | None ->
      let tm =
        Unix.gmtime (Int64.to_float session.time_created /. 1000.)
      in
      Printf.sprintf "%s session - %04d-%02d-%02dT%02d:%02d:%02d.%03dZ"
        (if session.parentID = None then "New" else "Child")
        (tm.tm_year + 1900) (tm.tm_mon + 1) tm.tm_mday tm.tm_hour
        tm.tm_min tm.tm_sec
        (Int64.to_int (Int64.rem session.time_created 1000L))

let format_session_transcript ?(thinking = true) ?(tools = true)
    (session : Session.t) messages =
  let tool_block name state =
    let input, output =
      match state with
      | Message.Streaming { input } -> (input, "")
      | Message.Running { input; _ } ->
          ( Json.to_string_pretty
              (json_of_message_json (Message.Object input)),
            "" )
      | Message.Completed { input; content; _ } ->
          ( Json.to_string_pretty
              (json_of_message_json (Message.Object input)),
            content
            |> List.map (function
                 | Message.ToolText t -> t.text
                 | Message.ToolFile f -> Option.value f.name ~default:f.uri)
            |> String.concat "\n" )
      | Message.Error { input; error; _ } ->
          ( Json.to_string_pretty
              (json_of_message_json (Message.Object input)),
            error.message )
    in
    Printf.sprintf "**Tool: %s**\n\n**Input:**\n```json\n%s\n```\n\n%s"
      name input output
  in
  let body =
    messages
    |> List.filter_map (function
         | Message.User m -> Some ("## User\n\n" ^ m.text)
         | Message.Shell m ->
             Some
               (Printf.sprintf "## Shell\n\n```\n$ %s\n%s\n```" m.command
                  (match m.output with
                   | Some output -> output.output
                   | None -> ""))
         | Message.Assistant m ->
             let content =
               m.content
               |> List.filter_map (function
                    | Message.Text t -> Some t.text
                    | Message.Reasoning r ->
                        if thinking then
                          Some ("_Thinking:_\n\n" ^ r.text)
                        else None
                    | Message.Compaction_part _ -> None
                    | Message.Tool { name; state; _ } ->
                        if tools then Some (tool_block name state)
                        else None)
             in
             if content = [] then None
             else
               Some ("## Assistant\n\n" ^ String.concat "\n\n" content)
         | _ -> None)
  in
  Printf.sprintf
    "# %s\n\n**Session ID:** %s\n**Created:** %s\n**Updated:** %s\n\n---\n\n%s\n"
    (session_title_fallback session) session.id
    (format_updated session.time_created)
    (format_updated session.time_updated)
    (String.concat "\n\n---\n\n" body)

let export_by_id store ~project_id ~directory ?(sanitize = false) session_id =
  match Session_store.get store session_id with
  | None -> Error (Printf.sprintf "Session not found: %s" session_id)
  | Some session -> Ok (export { session; project_id; directory } ~sanitize ())

(* export without an id in a non-interactive terminal *)
let export_no_id_error =
  "Pass a session ID when running without an interactive terminal"

(* --- import --- *)

type import_result = Imported of string | Already_exists

let import_already_exists_output = "Session already exists" ^ eol

let field name = function
  | Json.Object fields -> List.assoc_opt name fields
  | _ -> None

let string_field name json =
  match field name json with Some (Json.String s) -> Some s | _ -> None

let int64_field name json =
  match field name json with
  | Some (Json.Number raw) -> Int64.of_string_opt raw
  | _ -> None

let model_of_json = function
  | Json.Object _ as value -> (
      match (string_field "id" value, string_field "providerID" value) with
      | Some id, Some providerID ->
          Some
            {
              Message.id;
              providerID;
              variant = string_field "variant" value;
            }
      | _ -> None)
  | _ -> None

(* Parse an exported transcript ({info, messages}); the server
   validates it, including exports from earlier releases. *)
let bad_request = "Error: Failed to import session: Bad Request"

let valid_info info =
  let num name =
    match field name info with Some (Json.Number _) -> true | _ -> false
  in
  let tokens_ok =
    match field "tokens" info with
    | Some tokens ->
        let n name =
          match field name tokens with
          | Some (Json.Number _) -> true
          | _ -> false
        in
        n "input" && n "output" && n "reasoning"
        &&
        (match field "cache" tokens with
         | Some cache ->
             (match field "read" cache with
              | Some (Json.Number _) -> true
              | _ -> false)
             &&
             (match field "write" cache with
              | Some (Json.Number _) -> true
              | _ -> false)
         | None -> false)
    | None -> false
  in
  let time_ok =
    match field "time" info with
    | Some time ->
        (match field "created" time with
         | Some (Json.Number _) -> true
         | _ -> false)
        &&
        (match field "updated" time with
         | Some (Json.Number _) -> true
         | _ -> false)
    | None -> false
  in
  let location_ok =
    match field "location" info with
    | Some loc -> string_field "directory" loc <> None
    | None -> false
  in
  string_field "projectID" info <> None && num "cost" && tokens_ok
  && time_ok && location_ok

let import_parse text =
  match Json.parse text with
  | Error _ -> Error "SchemaError: Expected a valid JSON string"
  | Ok (Json.Object _ as data) -> (
      match (field "info" data, field "messages" data) with
      | Some info, Some (Json.Array raw_messages) -> (
          match string_field "id" info with
          | Some session_id
            when String.length session_id >= 3
                 && String.sub session_id 0 3 = "ses"
                 && valid_info info ->
              let rec decode acc = function
                | [] -> Ok (List.rev acc)
                | raw :: rest -> (
                    match
                      Message_json.of_json (message_json_of_json raw)
                    with
                    | Ok message -> decode (message :: acc) rest
                    | Error _ -> Error bad_request)
              in
              Result.map
                (fun messages -> (info, session_id, List.filter is_settled messages))
                (decode [] raw_messages)
          | _ -> Error bad_request)
      | _ -> Error bad_request)
  | Ok _ -> Error "SchemaError: Expected object"

let import_into ?directory ?project_id store text =
  match import_parse text with
  | Error message -> Error message
  | Ok (info, session_id, messages) ->
      if Session_store.get store session_id <> None then Ok Already_exists
      else
        let ids = List.map Message.id messages in
        let rec has_dup seen = function
          | [] -> false
          | id :: rest -> List.mem id seen || has_dup (id :: seen) rest
        in
        (* Message ids are global: importing ids already owned by
           another session would make id-keyed prompt/message
           lookups resolve across conversations. *)
        let owned_elsewhere =
          List.exists
            (fun id -> Session_store.find_message_owner store id <> None)
            ids
        in
        if has_dup [] ids || owned_elsewhere then
          Error
            (Printf.sprintf "Session messages already exist: %s" session_id)
        else
          let parentID = string_field "parentID" info in
          match parentID with
          | Some parent_id when Session_store.get store parent_id = None ->
              Error (Printf.sprintf "Session not found: %s" parent_id)
          | _ ->
              let time = field "time" info in
              let created =
                Option.bind time (int64_field "created")
                |> Option.value ~default:(Message.now_ms ())
              in
              (* transfer.ts import: time.updated is the import
                 time; busy/viewed clamp to idle, outcome only
                 survives with an idle time. *)
              let updated = Message.now_ms () in
              let idle = Option.bind time (int64_field "idle") in
              let clamp_to_idle name =
                match (idle, Option.bind time (int64_field name)) with
                | Some idle, Some value -> Some (min idle value)
                | _ -> None
              in
              let outcome =
                match idle with
                | Some _ -> string_field "outcome" info
                | None -> None
              in
              let number_field name json =
                match field name json with
                | Some (Json.Number raw) -> float_of_string_opt raw
                | _ -> None
              in
              let tokens =
                match field "tokens" info with
                | Some tokens ->
                    let int name json =
                      Option.value (number_field name json) ~default:0.
                      |> int_of_float
                    in
                    let cache = field "cache" tokens in
                    {
                      Session.input = int "input" tokens;
                      output = int "output" tokens;
                      reasoning = int "reasoning" tokens;
                      cache_read =
                        (match cache with
                         | Some cache -> int "read" cache
                         | None -> 0);
                      cache_write =
                        (match cache with
                         | Some cache -> int "write" cache
                         | None -> 0);
                    }
                | None -> Session.zero_tokens
              in
              let metadata =
                match field "metadata" info with
                | Some (Json.Object fields) -> Some fields
                | _ -> None
              in
              let location =
                match directory with
                | Some directory ->
                    Some { Session.directory; workspaceID = None }
                | None -> (
                    match field "location" info with
                | Some loc ->
                    Option.map
                      (fun directory ->
                        {
                          Session.directory;
                          workspaceID = string_field "workspaceID" loc;
                        })
                      (string_field "directory" loc)
                    | None -> None)
              in
              let session =
                Session.create ?parentID:(string_field "parentID" info)
                  ?projectID:
                    (match project_id with
                     | Some _ as p -> p
                     | None -> string_field "projectID" info)
                  ?agent:(string_field "agent" info)
                  ?model:(Option.bind (field "model" info) model_of_json)
                  ?cost:(number_field "cost" info) ~tokens ?outcome
                  ?title:(string_field "title" info) ?location
                  ?subpath:(string_field "subpath" info) ?metadata
                  ?permissions:(field "permissions" info)
                  ~time_created:created ~time_updated:updated
                  ?time_busy:(clamp_to_idle "busy") ?time_idle:idle
                  ?time_viewed:(clamp_to_idle "viewed")
                  ?time_archived:
                    (Option.bind time (int64_field "archived"))
                  session_id
              in
              session.Session.messages_rev <- List.rev messages;
              ignore (Session_store.put store session);
              Ok (Imported session_id)

let import_output = function
  | Imported session_id ->
      Printf.sprintf "Imported session: %s%s" session_id eol
  | Already_exists -> import_already_exists_output
