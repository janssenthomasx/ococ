(* Host handler for the namespace tools (tool/plugin/{opencode,
   cross-session,session-search,session-interrupt,artifact,
   mcp-resource,mcp-events,machine,automation}.ts), composed by the
   CLI from the location's real services: session store + deep
   inbox/location state, worktree service, model catalog, the
   server-gap artifact/automation/machine collections and registry,
   and the MCP wiring. Tool_loop dispatch validates the leaf first
   (Tool_namespace.validate), then calls [handler] with the
   qualified path; a handler returns model content, structured
   output and metadata, or the model-facing failure message with
   the original wording. *)

type env = {
  session_id : string;
  store : Session_store.t;
  deep : Session_deep.state;
  agents : Agent.registry;
  catalog : Models_catalog.catalog;
  project_id : string;
  directory : string;
  home : string;
  gates : Tool_namespace.gates;
  persist : Session.t -> unit;
  (* sessions.prompt: admit into the target inbox with the
     sessionOrigin metadata and wake it (steer) or leave it queued. *)
  deliver_prompt :
    session_id:string ->
    text:string ->
    delivery:string ->
    origin:string ->
    unit;
  (* jobs.cancelSession + sessions.interrupt for one session; the
     recursive child walk lives in [handler]. *)
  interrupt_session : string -> unit;
  worktree : unit -> Worktree.service * Worktree.project;
  server_state : Server_gap.state;
  mcp : unit -> Mcp_wiring.t;
}

type outcome =
  (string * Message.json option * (string * Message.json) list option, string)
  result

(* Environment of the calling session, installed by the CLI
   wiring per call: (environment.local, environment.id is the
   local id). Registration gates and the handler recheck share
   these (move/worktree/cross-session vs machine/automation). *)
let local_environment : (bool * bool) ref = ref (true, true)

(* Skill lookup for the read_mcp_resource skill:// guard:
   skill id -> its files are virtual (skill:// path). *)
let skill_virtual : (string -> bool) ref = ref (fun _ -> false)

let ok ?output content : outcome = Ok (content, output, None)
let fail message : outcome = Error message

let fields = function Message.Object fields -> fields | _ -> []

let string_field input name =
  match List.assoc_opt name (fields input) with
  | Some (Message.String value) -> Some value
  | _ -> None

let bool_field input name =
  match List.assoc_opt name (fields input) with
  | Some (Message.Bool value) -> Some value
  | _ -> None

let int_field input name =
  match List.assoc_opt name (fields input) with
  | Some (Message.Int value) -> Some value
  | Some (Message.Float value) -> Some (int_of_float value)
  | _ -> None

let rec json_of_message : Message.json -> Json.t = function
  | Message.Null -> Json.Null
  | Message.Bool value -> Json.Bool value
  | Message.Int value -> Json.Number (string_of_int value)
  | Message.Float value -> Json.Number (Printf.sprintf "%g" value)
  | Message.String text -> Json.String text
  | Message.Array items -> Json.Array (List.map json_of_message items)
  | Message.Object fields ->
      Json.Object
        (List.map (fun (key, value) -> (key, json_of_message value)) fields)

let rec message_of_json : Json.t -> Message.json = function
  | Json.Null -> Message.Null
  | Json.Bool value -> Message.Bool value
  | Json.Number text -> (
      match int_of_string_opt text with
      | Some value -> Message.Int value
      | None -> (
          match float_of_string_opt text with
          | Some value -> Message.Float value
          | None -> Message.String text))
  | Json.String text -> Message.String text
  | Json.Array items -> Message.Array (List.map message_of_json items)
  | Json.Object fields ->
      Message.Object
        (List.map (fun (key, value) -> (key, message_of_json value)) fields)

(* Output-only tools: without content the model reads the
   stringified output (tool/runtime.ts), Code Mode reads output. *)
let output_only output =
  ok ~output:(message_of_json output) (Json.to_string output)

let iso_of_ms ms =
  let seconds = Int64.to_float ms /. 1000. in
  let tm = Unix.gmtime seconds in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02d.%03dZ" (tm.Unix.tm_year + 1900)
    (tm.Unix.tm_mon + 1) tm.Unix.tm_mday tm.Unix.tm_hour tm.Unix.tm_min
    tm.Unix.tm_sec
    (Int64.to_int (Int64.rem ms 1000L))

let now_iso () = iso_of_ms (Message.now_ms ())

(* ---------- gates (plugin registration conditions) ---------- *)

(* machine: Flag machines; automation: config automations latest
   (default true); artifact: Flag artifacts; session search/read:
   Flag sqlite_fts. The CLI resolves flags/config into [gates];
   [handler] rechecks per call, as automation's caller does. *)
let gates_of ~machines ~automations ~artifacts ~session_search :
    Tool_namespace.gates =
  { machines; automations; artifacts; session_search }

(* artifact_create description rendered from the active providers
   (artifact.ts renderCreateDescription). The CLI fills
   [artifact_providers] with the local provider plus any plugin
   providers (the Console provider while connected); the default
   is the registry default. *)
let artifact_local_prompt = Artifact_provider.local_prompt

let artifact_providers : Artifact_provider.registry ref =
  Artifact_provider.active

let artifact_create_description () =
  match
    Artifact_provider.render_create_description !artifact_providers
  with
  | Some description -> description
  | None ->
      Tool_namespace.artifact_create_description
        ~default_provider:
          (("local", [ "static" ], [ "local" ]), artifact_local_prompt)
        ~others:[]

(* ---------- session helpers ---------- *)

let session_not_found session_id = "Session not found: " ^ session_id

(* experimental.subagent_depth, installed by the CLI wiring
   (same pattern as search_db); default until then. *)
let depth_limit = ref Tool_task.Subagent.default_depth_limit

(* session.renamed funnel, installed by cli wiring
   (notify_title_changed: ACP + serve SSE). *)
let on_title_changed : (session_id:string -> title:string -> unit) option ref =
  ref None

let caller env =
  match Session_store.get env.store env.session_id with
  | None -> Error (session_not_found env.session_id)
  | Some session -> (
      match
        Tool_task.Subagent.depth_reached ~store:env.store
          ~limit:!depth_limit session
      with
      | Some limit -> Error (Tool_namespace.depth_limit_reached limit)
      | None -> Ok session)

let resolve_path ~base input =
  let input = String.trim input in
  let expanded = Session_deep.expand_home (Sys.getenv_opt "HOME" |> Option.value ~default:"") input in
  Session_deep.normalize_path
    (if Filename.is_relative expanded then Filename.concat base expanded
     else expanded)

let is_dir path = try Sys.is_directory path with _ -> false

(* ---------- opencode.session.rename / move ---------- *)

let rename env input =
  let session_id =
    Option.value (string_field input "sessionID") ~default:env.session_id
  in
  match Tool_namespace.rename_title input with
  | Error message -> fail message
  | Ok title -> (
      match Session_store.get env.store session_id with
      | None -> fail (Printf.sprintf "Unable to rename session %s" session_id)
      | Some session ->
          session.Session.title <- Some title;
          Session.touch session;
          env.persist session;
          (match !on_title_changed with
           | Some notify -> notify ~session_id ~title
           | None -> ());
          ok
            ~output:
              (Message.Object
                 [
                   ("sessionID", Message.String session_id);
                   ("title", Message.String title);
                 ])
            (Tool_namespace.renamed_content session_id title))

let move env input =
  let session_id =
    Option.value (string_field input "sessionID") ~default:env.session_id
  in
  let directory_input = Option.value (string_field input "directory") ~default:"" in
  match Session_store.get env.store session_id with
  | None ->
      fail (Printf.sprintf "Unable to move session to %s" directory_input)
  | Some session ->
      if session.Session.location.workspaceID <> None then
        fail
          (Printf.sprintf
             "Unable to move session %s: a session in a workspace \
              environment cannot change directories."
             session_id)
      else
        let directory =
          resolve_path ~base:session.Session.location.directory directory_input
        in
        (match
           Session_deep.resolve_destination
             ~session_directory:session.Session.location.directory
             ~home:env.home directory_input
         with
        | Error _ ->
            fail
              (Printf.sprintf "Unable to move session to %s" directory_input)
        | Ok location ->
            (* session.move delivery steer: admitted to the inbox,
               applied at the next safe boundary; an idle session
               applies now (move.ts). *)
            if Session_deep.is_active env.deep session_id then
              ignore
                (Session_deep.admit env.deep ~session_id
                   ~id:("msg_" ^ Message.Identifier.ascending ())
                   ~kind:"move" ~payload:(Session_deep.move_payload location)
                   ~delivery:"steer" ~admitted_after:0)
            else begin
              Session_deep.apply_move env.deep ~session_id location;
              session.Session.location <-
                { directory = location.directory; workspaceID = None };
              session.Session.projectID <- location.project_id;
              session.Session.subpath <- location.subpath;
              Session.touch session;
              env.persist session
            end;
            ok
              ~output:
                (Message.Object
                   [
                     ("sessionID", Message.String session_id);
                     ("directory", Message.String directory);
                   ])
              (Tool_namespace.moved_content session_id directory))

(* ---------- opencode.worktree_* ---------- *)

let worktree_create env input =
  let name = Option.value (string_field input "name") ~default:"" in
  let service, project = env.worktree () in
  match
    Worktree.create service project
      { Worktree.project_id = project.id; name = Some (String.trim name); branch = None; from = None; directory = None }
  with
  | Ok info ->
      ok
        ~output:(message_of_json (Worktree.info_to_json info))
        (Tool_namespace.worktree_created_content info.directory)
  | Error _ -> fail (Printf.sprintf "Unable to create worktree %s" name)

let worktree_list env =
  let service, project = env.worktree () in
  match Worktree.refresh service project with
  | Error _ -> fail "Unable to list worktrees"
  | Ok () ->
      output_only
        (Json.Object
           [ ("worktrees", Worktree.list_to_json (Worktree.list service project)) ])

let worktree_remove env input =
  let directory = Option.value (string_field input "directory") ~default:"" in
  let force = Option.value (bool_field input "force") ~default:false in
  let service, project = env.worktree () in
  let absolute = resolve_path ~base:env.directory directory in
  match
    Worktree.remove service project
      { Worktree.project_id = project.id; directory = absolute; force }
  with
  | Ok () ->
      ok
        ~output:
          (Message.Object
             [
               ("directory", Message.String absolute);
               ("removed", Message.Bool true);
             ])
        (Tool_namespace.worktree_removed_content absolute)
  | Error error ->
      let kind, strategy =
        match error with
        | Worktree.Directory_unavailable _ -> (`Directory_unavailable, None)
        | Worktree.Invalid_directory _ -> (`Invalid_directory, None)
        | Worktree.Strategy_unavailable id -> (`Strategy_unavailable, Some id)
        | _ when Worktree.error_force_required error = Some true ->
            (`Force_required, None)
        | _ -> (`Other, None)
      in
      fail
        (Tool_namespace.worktree_remove_failure ~directory:absolute ~kind
           ?strategy ())

(* ---------- opencode.models ---------- *)

let models env input =
  let own =
    Option.bind (Session_store.get env.store env.session_id) (fun session ->
        Option.map
          (fun (ref : Message.model_ref) -> ref.providerID)
          session.Session.model)
  in
  let type_ = Option.value (string_field input "type") ~default:"chat" in
  let entries =
    List.concat_map
      (fun (snapshot : Models_catalog.snapshot) ->
        snapshot.models
        |> List.filter (fun (model : Models_catalog.model_info) ->
               model.type_ = type_ && model.enabled)
        |> List.map (fun (model : Models_catalog.model_info) ->
               ( {
                   Tool_namespace.provider_id = model.provider_id;
                   provider_name = snapshot.provider.name;
                   id = model.id;
                   name = model.name;
                   released = int_of_float model.released;
                   family = model.family;
                 },
                 List.map
                   (fun (variant : Models_catalog.variant) -> variant.id)
                   model.variants,
                 message_of_json
                   (Json.Array
                      (List.map Models_catalog.cost_to_json model.cost)),
                 model.status )))
      env.catalog
  in
  output_only
    (json_of_message
       (Tool_namespace.models_output_json ~own
          ~query:(string_field input "query")
          ~provider:(string_field input "provider")
          ~all:(Option.value (bool_field input "all") ~default:false)
          ~limit:(Option.value (int_field input "limit") ~default:20)
          ~offset:(Option.value (int_field input "offset") ~default:0)
          entries))

(* ---------- opencode.session.create / prompt ---------- *)

let session_create env input =
  match caller env with
  | Error message ->
      (* Depth refusal is a ToolFailure and passes through;
         anything else settles as the bare wrapper. *)
      if String.starts_with ~prefix:"Subagent depth limit reached" message
      then fail message
      else fail "Unable to create session"
  | Ok from ->
      let directory =
        resolve_path ~base:from.Session.location.directory
          (Option.value (string_field input "directory") ~default:".")
      in
      if not (is_dir directory) then
        fail (Tool_namespace.directory_missing directory)
      else
        let agent_id = string_field input "agent" in
        let agent =
          match agent_id with
          | None -> Agent.selected_default env.agents
          | Some id -> Agent.get env.agents id
        in
        (match agent with
        | Some agent when not agent.hidden && agent.mode <> Agent.Subagent ->
            let model =
              match string_field input "model" with
              | None -> Ok from.Session.model
              | Some text -> (
                  match Model_ref.parse text with
                  | Ok ref ->
                      Ok
                        (Some
                           {
                             Message.id = ref.model_id;
                             providerID = ref.provider_id;
                             variant = ref.variant;
                           })
                  | Error message -> Error message)
            in
            (match model with
            | Error message -> fail message
            | Ok model -> (
                match
                  Session_store.create env.store
                    ~projectID:(Project_id.resolve directory) ~agent:agent.id
                    ?model ?title:(string_field input "title")
                    ~location:{ directory; workspaceID = None }
                    ?permissions:from.Session.permissions ()
                with
                | Error (Session_store.Not_found _) ->
                    fail "Unable to create session"
                | Ok session ->
                    env.persist session;
                    let prompt = string_field input "prompt" in
                    Option.iter
                      (fun text ->
                        env.deliver_prompt ~session_id:session.Session.id
                          ~text ~delivery:"steer" ~origin:from.Session.id)
                      prompt;
                    ok
                      ~output:
                        (Message.Object
                           [
                             ("sessionID", Message.String session.Session.id);
                             ("directory", Message.String directory);
                           ])
                      (Tool_namespace.session_created_content session.Session.id
                         directory ~prompt:(prompt <> None))))
        | _ ->
            fail
              (Tool_namespace.agent_cannot_run
                 (Option.value agent_id ~default:"default")))

let session_prompt env input =
  let session_id = Option.value (string_field input "sessionID") ~default:"" in
  match caller env with
  | Error message ->
      if String.starts_with ~prefix:"Subagent depth limit reached" message
      then fail message
      else fail (Printf.sprintf "Unable to prompt session %s" session_id)
  | Ok from -> (
      match Session_store.get env.store session_id with
      | None ->
          fail (Printf.sprintf "Unable to prompt session %s" session_id)
      | Some target ->
          env.deliver_prompt ~session_id:target.Session.id
            ~text:(Option.value (string_field input "text") ~default:"")
            ~delivery:
              (if Option.value (bool_field input "queue") ~default:false
               then "queue"
               else "steer")
            ~origin:from.Session.id;
          ok
            ~output:(Message.Object [ ("delivered", Message.Bool true) ])
            (Tool_namespace.prompt_delivered_content target.Session.id))

(* ---------- opencode.session.search / read ---------- *)

let session_summary (session : Session.t) =
  Json.Object
    ([
       ("sessionID", Json.String session.id);
       ("title", Json.String (Option.value session.title ~default:""));
       ("directory", Json.String session.location.directory);
       ("created", Json.String (iso_of_ms session.time_created));
       ("updated", Json.String (iso_of_ms session.time_updated));
     ]
    @
    match session.parentID with
    | Some parent -> [ ("parentID", Json.String parent) ]
    | None -> [])

let message_text (message : Message.t) =
  match message with
  | Message.Compaction { status = Message.Compaction_completed { summary; _ }; _ } ->
      summary
  | Message.Compaction _ -> ""
  | _ -> Message.text_of message

let message_id (message : Message.t) = Message.id message
let message_time (message : Message.t) = Message.time_created message

let contains_ci haystack needle =
  let haystack = String.lowercase_ascii haystack in
  let needle = String.lowercase_ascii needle in
  let rec go i =
    i + String.length needle <= String.length haystack
    && (String.sub haystack i (String.length needle) = needle || go (i + 1))
  in
  needle = "" || go 0

let snippet text terms =
  let lower = String.lowercase_ascii text in
  let index =
    List.fold_left
      (fun acc term ->
        let term = String.lowercase_ascii term in
        let rec find i =
          if i + String.length term > String.length lower then None
          else if String.sub lower i (String.length term) = term then Some i
          else find (i + 1)
        in
        match (acc, find 0) with
        | Some a, Some b -> Some (min a b)
        | Some _ as a, None -> a
        | None, found -> found)
      None terms
    |> Option.value ~default:0
  in
  let start = max 0 (index - 120) in
  let length = min (String.length text - start) 240 in
  String.sub text start length

(* The wired database, when the CLI has one: session search then
   runs over the FTS5 index (session/search.ts), building it first
   if needed. Without a database the in-memory scan below answers. *)
let search_db : Sqlite_store.t option ref = ref None

let session_search_fts env input =
  match !search_db with
  | None -> None
  | Some db -> (
      match Session_search.build_all db with
      | Error message -> Some (fail message)
      | Ok () -> (
          let scope_all = string_field input "scope" = Some "all" in
          match
            Session_search.search db
              {
                Session_search.query = string_field input "query";
                project_id =
                  (if scope_all then None else Some env.project_id);
                session_id = string_field input "sessionID";
                directory = string_field input "directory";
                subagents = bool_field input "subagents";
                limit = int_field input "limit";
                offset = int_field input "offset";
              }
          with
          | Ok output -> Some (output_only output)
          | Error message -> Some (fail message)))

(* SessionSearch over the in-memory store when no database is wired:
   same output shape, ranking by matching messages then recency. *)
let session_search_memory env input =
  let query = string_field input "query" in
  let scope_all = string_field input "scope" = Some "all" in
  let only_session = string_field input "sessionID" in
  let directory = string_field input "directory" in
  let subagents = bool_field input "subagents" in
  let offset = max 0 (Option.value (int_field input "offset") ~default:0) in
  let sessions =
    Session_store.list env.store ~limit:max_int ()
    |> List.filter (fun (session : Session.t) ->
           (match only_session with
           | Some id -> session.id = id
           | None -> scope_all || session.projectID = env.project_id)
           &&
           match directory with
           | None -> true
           | Some directory ->
               session.location.directory = directory
               || String.starts_with
                    ~prefix:(directory ^ "/")
                    session.location.directory)
  in
  match query with
  | None | Some "" ->
      let sessions =
        if Option.value subagents ~default:false then sessions
        else
          List.filter
            (fun (session : Session.t) -> session.parentID = None)
            sessions
      in
      let limit =
        let limit = Option.value (int_field input "limit") ~default:20 in
        max 1 (min 100 limit)
      in
      let page =
        sessions |> List.filteri (fun i _ -> i >= offset && i < offset + limit)
      in
      let next =
        if offset + limit < List.length sessions then
          Json.Number (string_of_int (offset + limit))
        else Json.Null
      in
      output_only
        (Json.Object
           [
             ("next", next);
             ("sessions", Json.Array (List.map session_summary page));
           ])
  | Some query ->
      let terms =
        query |> String.split_on_char ' '
        |> List.filter (fun term -> term <> "")
      in
      let results =
        sessions
        |> List.filter_map (fun (session : Session.t) ->
               let title_match =
                 Option.fold ~none:false
                   ~some:(fun title ->
                     List.exists (contains_ci title) terms)
                   session.title
               in
               let matches =
                 (* listed may be metadata; scan history uncached *)
                 (match
                    Session_store.load_uncached env.store session.Session.id
                  with
                  | Some full -> Session.history full
                  | None -> Session.history session)
                 |> List.filter (fun message ->
                        let text = message_text message in
                        text <> ""
                        && List.exists (contains_ci text) terms)
                 |> List.map (fun message ->
                        Json.Object
                          [
                            ("messageID", Json.String (message_id message));
                            ("type", Json.String (Message.type_name message));
                            ( "time",
                              Json.String (iso_of_ms (message_time message)) );
                            ( "snippet",
                              Json.String (snippet (message_text message) terms)
                            );
                          ])
               in
               let matches =
                 if title_match && matches = [] then
                   [
                     Json.Object
                       [
                         ("type", Json.String "title");
                         ( "time",
                           Json.String (iso_of_ms session.time_updated) );
                         ( "snippet",
                           Json.String (Option.value session.title ~default:"")
                         );
                       ];
                   ]
                 else matches
               in
               if matches = [] then None
               else
                 Some
                   ( List.length matches,
                     session,
                     List.filteri (fun i _ -> i < 3) matches ))
        |> List.sort (fun (a_count, a, _) (b_count, b, _) ->
               match compare b_count a_count with
               | 0 -> Int64.compare b.Session.time_updated a.Session.time_updated
               | order -> order)
      in
      let limit =
        let limit = Option.value (int_field input "limit") ~default:5 in
        max 1 (min 20 limit)
      in
      let page = List.filteri (fun i _ -> i < limit) results in
      output_only
        (Json.Object
           [
             ( "results",
               Json.Array
                 (List.map
                    (fun (_, session, matches) ->
                      match session_summary session with
                      | Json.Object fields ->
                          Json.Object (fields @ [ ("matches", Json.Array matches) ])
                      | other -> other)
                    page) );
           ])

let call_summary ~full (part : Message.assistant_content) =
  match part with
  | Message.Tool { name; state; _ } ->
      let input_json =
        match state with
        | Message.Streaming { input } -> Json.String input
        | Message.Running { input; _ }
        | Message.Completed { input; _ }
        | Message.Error { input; _ } ->
            json_of_message (Message.Object input)
      in
      if not full then
        let input = Json.to_string input_json in
        let input =
          if String.length input > 120 then String.sub input 0 120 else input
        in
        Some (Json.String (name ^ " " ^ input))
      else
        let status = Message.tool_state_status state in
        let output, error =
          match state with
          | Message.Completed { content; _ } ->
              ( Some
                  (String.concat "\n"
                     (List.filter_map
                        (function
                          | Message.ToolText { text } -> Some text
                          | Message.ToolFile _ -> None)
                        content)),
                None )
          | Message.Error { error; _ } -> (None, Some error.Message.message)
          | _ -> (None, None)
        in
        Some
          (Json.Object
             ([
                ("name", Json.String name);
                ("status", Json.String status);
                ("input", Json.String (Json.to_string input_json));
              ]
             @ (match output with
               | Some output -> [ ("output", Json.String output) ]
               | None -> [])
             @
             match error with
             | Some error -> [ ("error", Json.String error) ]
             | None -> []))
  | _ -> None

let session_read env input =
  let session_id = Option.value (string_field input "sessionID") ~default:"" in
  match Session_store.get env.store session_id with
  | None -> fail (session_not_found session_id)
  | Some session ->
      let full = Option.value (bool_field input "full") ~default:false in
      let visible =
        Session.history session
        |> List.filter (fun message ->
               match Message.type_name message with
               | "user" | "assistant" | "compaction" | "shell" | "synthetic"
               | "skill" ->
                   true
               | "system" -> full
               | _ -> false)
      in
      let limit =
        let limit = Option.value (int_field input "limit") ~default:7 in
        max 1 (min 50 limit)
      in
      let direction =
        Option.value (string_field input "direction") ~default:"around"
      in
      let anchor = string_field input "messageID" in
      let index_of id =
        let rec go i = function
          | [] -> None
          | message :: rest ->
              if message_id message = id then Some i else go (i + 1) rest
        in
        go 0 visible
      in
      (match anchor with
      | Some id when index_of id = None ->
          fail
            (Printf.sprintf "Message %s not found in session %s" id session_id)
      | _ ->
          let total = List.length visible in
          let start, count =
            match (anchor, direction) with
            | None, "after" -> (0, min limit total)
            | None, _ -> (max 0 (total - limit), min limit total)
            | Some id, "before" ->
                let index = Option.value (index_of id) ~default:0 in
                (max 0 (index - limit), min limit index)
            | Some id, "after" ->
                let index = Option.value (index_of id) ~default:0 in
                (index + 1, min limit (total - index - 1))
            | Some id, _ ->
                let index = Option.value (index_of id) ~default:0 in
                let start = max 0 (index - (limit / 2)) in
                let start = min start (max 0 (total - limit)) in
                (start, min limit (total - start))
          in
          let page =
            visible |> List.filteri (fun i _ -> i >= start && i < start + count)
          in
          let older =
            if start > 0 then
              Some (message_id (List.nth visible (start - 1)))
            else None
          in
          let newer =
            if start + count < total then
              Some (message_id (List.nth visible (start + count)))
            else None
          in
          let render message =
            let text = message_text message in
            let calls =
              match message with
              | Message.Assistant { content; _ } ->
                  List.filter_map (call_summary ~full) content
              | _ -> []
            in
            Json.Object
              ([
                 ("messageID", Json.String (message_id message));
                 ("type", Json.String (Message.type_name message));
                 ("time", Json.String (iso_of_ms (message_time message)));
               ]
              @ (if text = "" then [] else [ ("text", Json.String text) ])
              @ if calls = [] then [] else [ ("calls", Json.Array calls) ])
          in
          output_only
            (Json.Object
               ([ ("session", session_summary session) ]
               @ (match older with
                 | Some id -> [ ("older", Json.String id) ]
                 | None -> [])
               @ (match newer with
                 | Some id -> [ ("newer", Json.String id) ]
                 | None -> [])
               @ [ ("messages", Json.Array (List.map render page)) ])))

(* ---------- opencode.session.interrupt ---------- *)

let session_interrupt env input =
  let session_id = Option.value (string_field input "sessionID") ~default:"" in
  match Session_store.get env.store session_id with
  | None ->
      fail (Printf.sprintf "Unable to interrupt session %s" session_id)
  | Some _ ->
      let rec ancestor id =
        if id = session_id then true
        else
          match Session_store.get env.store id with
          | Some session -> (
              match session.parentID with
              | Some parent -> ancestor parent
              | None -> false)
          | None -> false
      in
      if ancestor env.session_id then
        fail Tool_namespace.interrupt_self_error
      else begin
        let rec stop id =
          env.interrupt_session id;
          Session_store.children env.store id
          |> List.iter (fun (child : Session.t) -> stop child.id)
        in
        stop session_id;
        let content = Tool_namespace.interrupted_content session_id in
        ok ~output:(Message.String content) content
      end

(* ---------- server-gap backed groups (artifact / automation) ---------- *)

let ensure_server_flags env =
  let state = env.server_state in
  let existing =
    match state.Server_gap.flags with Json.Object fields -> fields | _ -> []
  in
  let set name value fields =
    (name, Json.Bool value) :: List.remove_assoc name fields
  in
  state.Server_gap.flags <-
    Json.Object
      (existing
      |> set "artifacts" env.gates.artifacts
      |> set "automations" env.gates.automations
      |> set "machines" env.gates.machines);
  state.Server_gap.machines_enabled <- env.gates.machines;
  state.Server_gap.directory <- env.directory;
  state.Server_gap.project_id <- env.project_id

let server_call env ~operation ?(params = []) ?(body = Json.Object []) handler =
  ensure_server_flags env;
  let request : Http_server.request =
    {
      Http_server.method_ = "POST";
      path = "/";
      query = [];
      headers = [];
      body = Json.to_string body;
    }
  in
  match handler env.server_state request operation params with
  | None -> Error "No handler"
  | Some response -> (
      match Json.parse response.Http_server.body with
      | Ok json when response.status >= 200 && response.status < 300 ->
          let data =
            match Json.find "data" json with Some data -> data | None -> json
          in
          Ok data
      | Ok json ->
          Error
            (Option.value
               (match Json.find "message" json with
               | Some (Json.String message) -> Some message
               | _ -> None)
               ~default:response.body)
      | Error _ ->
          if response.status >= 200 && response.status < 300 then
            Ok Json.Null
          else Error response.body)

(* artifact source: files map, or a folder read whole (dotfiles and
   node_modules skipped, symlinks refused, 25/100 MiB limits). *)
let read_folder env directory =
  let folder = resolve_path ~base:env.directory directory in
  let resource_of absolute =
    if Tool_read.contains ~root:env.directory absolute then
      let root = env.directory in
      if absolute = root then "."
      else
        String.sub absolute (String.length root + 1)
          (String.length absolute - String.length root - 1)
    else absolute
  in
  let authorize_read targets =
    Permission.assert_leaf
      {
        Permission.action = "read";
        resources = List.map resource_of targets;
        save = Some [ "*" ];
        metadata = [];
      }
  in
  match Unix.lstat folder with
  | exception _ -> Error (Printf.sprintf "Unable to read %s" directory)
  | stat when stat.Unix.st_kind <> Unix.S_DIR
              && stat.Unix.st_kind <> Unix.S_LNK ->
      Error (Printf.sprintf "%s is not a folder" (resource_of folder))
  | _ ->
      (* A folder is read where it really is; a symlinked folder
         or parent landing outside the working directory needs
         its own read approval. *)
      let root = try Unix.realpath folder with _ -> folder in
      if not (is_dir root) then
        Error (Printf.sprintf "%s is not a folder" (resource_of folder))
      else begin
        (* The folder approval in Tool_namespace.permission_requests
           is lexical on the written directory; a symlinked folder
           landing outside also needs the external_directory
           approval the file tools ask for (artifact.ts realFolder
           authorizeRead), not only a read assert on the real root. *)
        (if Tool_read.contains ~root:env.directory folder then
           let target =
             Tool_read.resolve_target ~cwd:env.directory
               ~kind:File_access.Directory root
           in
           match target.external_directory with
           | None -> ()
           | Some external_ -> (
               match
                 Permission.assert_leaf
                   {
                     Permission.action = "external_directory";
                     resources = [ external_.resource ];
                     save =
                       Some
                         [
                           Option.value external_.save
                             ~default:external_.resource;
                         ];
                     metadata = [];
                   }
               with
               | Ok () -> ()
               | Error message -> raise (Failure message)));
        (if
           root <> folder
           && not (Tool_read.contains ~root:env.directory root)
         then
           match authorize_read [ root ] with
           | Ok () -> ()
           | Error message -> raise (Failure message));
        let manifest_path = Filename.concat root "artifact.json" in
        let manifest_stat =
          match Unix.lstat manifest_path with
          | stat -> Some stat
          | exception _ -> None
        in
        match manifest_stat with
        | Some stat when stat.Unix.st_kind <> Unix.S_REG ->
            Error
              "Can't publish artifact.json: symlinks and special files \
               aren't published"
        | _ ->
            let read_bytes absolute =
              let ic = open_in_bin absolute in
              Fun.protect
                ~finally:(fun () -> close_in ic)
                (fun () -> really_input_string ic (in_channel_length ic))
            in
            let manifest_raw =
              match manifest_stat with
              | None -> None
              | Some _ -> (
                  match authorize_read [ manifest_path ] with
                  | Error message -> raise (Failure message)
                  | Ok () -> Some (read_bytes manifest_path))
            in
            let declared =
              match manifest_raw with
              | None -> None
              | Some raw -> (
                  match Json.parse raw with
                  | Ok (Json.Object fields) ->
                      let path name =
                        match List.assoc_opt name fields with
                        | Some (Json.String value) -> Some value
                        | _ -> None
                      in
                      let migrations =
                        match List.assoc_opt "bindings" fields with
                        | Some (Json.Array bindings) ->
                            List.concat_map
                              (function
                                | Json.Object binding -> (
                                    match
                                      List.assoc_opt "migrations" binding
                                    with
                                    | Some (Json.Array paths) ->
                                        List.filter_map
                                          (function
                                            | Json.String path -> Some path
                                            | _ -> None)
                                          paths
                                    | _ -> [])
                                | _ -> [])
                              bindings
                        | _ -> []
                      in
                      (* artifact.ts normalizePath: a declared path
                         must stay relative inside the folder; a
                         ../ segment would otherwise publish files
                         outside it (symlinks are refused below, but
                         a declared traversal is not a symlink). *)
                      let normalize_declared raw =
                        let trimmed =
                          String.map
                            (fun c -> if c = '\\' then '/' else c)
                            raw
                        in
                        let rec strip value =
                          if String.starts_with ~prefix:"./" value then
                            strip
                              (String.sub value 2
                                 (String.length value - 2))
                          else if String.starts_with ~prefix:"/" value
                          then
                            strip
                              (String.sub value 1
                                 (String.length value - 1))
                          else value
                        in
                        let trimmed = strip trimmed in
                        if trimmed = "" || String.contains trimmed '\000'
                        then
                          raise
                            (Failure
                               (Printf.sprintf
                                  "Invalid artifact file path: %S" raw));
                        let segments = String.split_on_char '/' trimmed in
                        if
                          List.exists
                            (fun part ->
                              part = "" || part = "." || part = "..")
                            segments
                        then
                          raise
                            (Failure
                               (Printf.sprintf
                                  "Artifact file path must stay relative: %S"
                                  raw));
                        String.concat "/" segments
                      in
                      Some
                        (List.map normalize_declared
                           (List.filter_map Fun.id
                              [ path "assets"; path "server" ]
                           @ migrations))
                  | _ -> Some [])
            in
            (* Collect first (declared paths only with a manifest),
               authorize every file, then read bytes. *)
            let pending =
              ref (match declared with Some paths -> paths | None -> [ "" ])
            in
            let found = ref [] in
            let failure = ref None in
            while !pending <> [] && !failure = None do
              let relative = List.hd !pending in
              pending := List.tl !pending;
              let absolute =
                if relative = "" then root
                else Filename.concat root relative
              in
              match Unix.lstat absolute with
              | exception _ -> ()
              | stat -> (
                  match stat.Unix.st_kind with
                  | Unix.S_DIR ->
                      Sys.readdir absolute |> Array.to_list
                      |> List.sort String.compare
                      |> List.iter (fun name ->
                             if
                               (not (String.starts_with ~prefix:"." name))
                               && name <> "node_modules"
                             then
                               pending :=
                                 !pending
                                 @ [
                                     (if relative = "" then name
                                      else relative ^ "/" ^ name);
                                   ])
                  | Unix.S_REG ->
                      if stat.Unix.st_size > 25 * 1024 * 1024 then
                        failure :=
                          Some
                            (Printf.sprintf
                               "%s is over the 25 MiB limit for one file"
                               relative)
                      else found := (relative, stat.Unix.st_size) :: !found
                  | _ ->
                      failure :=
                        Some
                          (Printf.sprintf
                             "Can't publish %s: symlinks and special files \
                              aren't published"
                             relative))
            done;
            match !failure with
            | Some message -> Error message
            | None ->
                let found = List.rev !found in
                let total =
                  List.fold_left (fun sum (_, size) -> sum + size) 0 found
                in
                if total > 100 * 1024 * 1024 then
                  Error "The folder is over the 100 MiB limit"
                else begin
                  (if found <> [] then
                     match
                       authorize_read
                         (List.map
                            (fun (relative, _) ->
                              Filename.concat root relative)
                            found)
                     with
                     | Ok () -> ()
                     | Error message -> raise (Failure message));
                  let files =
                    List.map
                      (fun (relative, _) ->
                        (relative, read_bytes (Filename.concat root relative)))
                      found
                  in
                  Ok
                    (match manifest_raw with
                     | Some raw -> ("artifact.json", raw) :: files
                     | None -> files)
                end
      end

let artifact_source env input =
  match Tool_namespace.artifact_source input with
  | Error message -> Error message
  | Ok `Files ->
      let files =
        match List.assoc_opt "files" (fields input) with
        | Some (Message.Object fields) ->
            List.filter_map
              (function
                | path, Message.String content -> Some (path, content)
                | _ -> None)
              fields
        | _ -> []
      in
      Ok (files, false)
  | Ok (`Directory directory) -> (
      try Result.map (fun files -> (files, true)) (read_folder env directory)
      with Failure message -> Error message)

let artifact_body ?(complete = false) env input files =
  Json.Object
    ([
       ( "files",
         Json.Object
           (List.map (fun (path, content) -> (path, Json.String content)) files)
       );
       ("sessionID", Json.String env.session_id);
     ]
    @ (match string_field input "title" with
      | Some title -> [ ("title", Json.String title) ]
      | None -> [])
    @ (match string_field input "entry" with
      | Some entry -> [ ("entry", Json.String entry) ]
      | None -> [])
    @ (match string_field input "provider" with
      | Some provider -> [ ("provider", Json.String provider) ]
      | None -> [])
    @ (match string_field input "visibility" with
       | Some visibility -> [ ("visibility", Json.String visibility) ]
       | None -> [])
    @ if complete then [ ("complete", Json.Bool true) ] else [])

(* Provider dispatch (artifact.ts create/get/update/remove over the
   provider registry): a named non-local provider, or a non-local
   default (Console while connected), publishes through the
   provider; local keeps the server-gap path below. Read/update/
   delete route by the recorded provider for the id when known,
   else the default provider. *)
let artifact_provider_for input =
  match string_field input "provider" with
  | Some id -> Artifact_provider.get !artifact_providers id
  | None -> Artifact_provider.default_provider !artifact_providers

let artifact_recorded_provider : (string, string) Hashtbl.t =
  Hashtbl.create 16

(* Artifact records (artifact.ts ArtifactTable row, as far as the
   provider path needs it): provider, title, url, entry, visibility,
   destination and times, persisted in the wired database's KV so
   read/update/delete route and report the real info after a
   restart, not just in this process. *)
type artifact_record = {
  provider : string;
  title : string;
  url : string;
  entry : string;
  visibility : string;
  destination : string;
  session_id : string option;
  time_created : int64;
  time_updated : int64;
  (* saveSnapshot: the last published files, whatever the
     provider, and their manifest. Read falls back to them when
     the live copy is pinned elsewhere; update carries the files
     a read leaves out from them. *)
  files : (string * string) list;
  manifest : Json.t;
  receipt : Json.t option;
}

let artifact_record_db : Sqlite_store.t option ref = ref None

let artifact_records : (string, artifact_record) Hashtbl.t =
  Hashtbl.create 16

let artifact_record_key id = "artifact-record:" ^ id

let artifact_record_json record =
  Json.Object
    ([
       ("provider", Json.String record.provider);
       ("title", Json.String record.title);
       ("url", Json.String record.url);
       ("entry", Json.String record.entry);
       ("visibility", Json.String record.visibility);
       ("destination", Json.String record.destination);
       ("timeCreated", Json.Number (Int64.to_string record.time_created));
       ("timeUpdated", Json.Number (Int64.to_string record.time_updated));
       ( "files",
         Json.Object
           (List.map
              (fun (path, content) -> (path, Json.String content))
              record.files) );
       ("manifest", record.manifest);
     ]
    @ (match record.session_id with
       | Some session_id -> [ ("sessionID", Json.String session_id) ]
       | None -> [])
    @ match record.receipt with
      | Some receipt -> [ ("receipt", receipt) ]
      | None -> [])

let artifact_record_of_json json =
  let string name =
    match Json.find name json with Some (Json.String v) -> v | _ -> ""
  in
  let time name =
    match Json.find name json with
    | Some (Json.Number text) ->
        Option.value (Int64.of_string_opt text) ~default:0L
    | _ -> 0L
  in
  if string "provider" = "" then None
  else
    Some
      {
        provider = string "provider";
        title = string "title";
        url = string "url";
        entry = string "entry";
        visibility = string "visibility";
        destination = string "destination";
        session_id =
          (match Json.find "sessionID" json with
          | Some (Json.String v) -> Some v
          | _ -> None);
        time_created = time "timeCreated";
        time_updated = time "timeUpdated";
        files =
          (match Json.find "files" json with
           | Some (Json.Object fields) ->
               List.filter_map
                 (function
                   | path, Json.String content -> Some (path, content)
                   | _ -> None)
                 fields
           | _ -> []);
        receipt = Json.find "receipt" json;
        manifest =
          Option.value (Json.find "manifest" json)
            ~default:
              (Json.Object
                 [
                   ("spa", Json.Bool false);
                   ("bindings", Json.Array []);
                   ("crons", Json.Array []);
                 ]);
      }

let artifact_record_save id record =
  Hashtbl.replace artifact_records id record;
  Hashtbl.replace artifact_recorded_provider id record.provider;
  match !artifact_record_db with
  | Some db -> Kv.set db (artifact_record_key id) (artifact_record_json record)
  | None -> ()

let artifact_record_load id =
  match Hashtbl.find_opt artifact_records id with
  | Some record -> Some record
  | None -> (
      match !artifact_record_db with
      | None -> None
      | Some db -> (
          match Kv.get db (artifact_record_key id) with
          | Some json -> (
              match artifact_record_of_json json with
              | Some record ->
                  Hashtbl.replace artifact_records id record;
                  Hashtbl.replace artifact_recorded_provider id
                    record.provider;
                  Some record
              | None -> None)
          | None -> None))

let artifact_record_remove id =
  Hashtbl.remove artifact_records id;
  Hashtbl.remove artifact_recorded_provider id;
  match !artifact_record_db with
  | Some db -> Kv.remove db (artifact_record_key id)
  | None -> ()

let artifact_provider_for_id id =
  let recorded =
    match artifact_record_load id with
    | Some record -> Some record.provider
    | None -> Hashtbl.find_opt artifact_recorded_provider id
  in
  match recorded with
  | Some provider_id -> Artifact_provider.get !artifact_providers provider_id
  | None -> Artifact_provider.default_provider !artifact_providers

(* artifact.ts destinationOf: where publishing goes; a wildcard
   would approve more than itself as a saved rule. *)
let destination_of (provider : Artifact_provider.provider)
    (target : Artifact_provider.target) =
  match provider.destination target with
  | Error message ->
      Error
        (Printf.sprintf "Artifact provider %s failed: %s" provider.id message)
  | Ok destination ->
      if String.contains destination '*' || String.contains destination '?'
      then
        Error
          (Printf.sprintf
             "Artifact provider %s failed: Destination %s must not contain * or ?"
             provider.id destination)
      else Ok destination

(* artifact.ts requireDestination: an artifact pinned elsewhere
   is never changed or forgotten from here; one published before
   destinations were pinned takes the current one only once the
   provider reads it there. *)
let require_destination (provider : Artifact_provider.provider) ~id record
    destination =
  match record with
  | None -> Ok destination
  | Some record ->
      if record.destination = destination then Ok destination
      else if
        record.destination = ""
        && (match provider.read id record.receipt with
           | Ok _ -> true
           | Error _ -> false)
      then Ok destination
      else if record.destination = "" then
        Error
          (Printf.sprintf
             "Provider %s couldn't confirm artifact %s at %s, so it isn't changed or deleted there."
             provider.id id destination)
      else
        Error
          (Printf.sprintf
             "Artifact %s was published to %s, but provider %s now publishes to %s. Switch back to change or delete it."
             id record.destination provider.id destination)

(* artifact_publish authorization (tool/plugin/artifact.ts publish):
   publishing past this server needs an explicit allow, a blanket
   permission allow doesn't grant it. The tool loop installs the
   authorizer for the call (policy + ask); it raises the loop's
   blocked/corrected/declined settlement. Without one there is no
   caller to ask, so the publish is refused. *)
let authorize_publish (provider : Artifact_provider.provider) ~destination
    ~visibility ~title =
  match !Permission.publish_authorizer with
  | None ->
      Error
        "Publishing an artifact past this server needs approval, and no permission prompt is available"
  | Some authorize ->
      authorize
        {
          Permission.provider = provider.id;
          destination;
          visibility;
          title;
        }

(* artifact.ts readBundle over the supplied files, through the
   server handler's bundle reader: entry/manifest/published/needs.
   The provider gets the public assets (assets folder stripped);
   the snapshot keeps the published layout. *)
let artifact_bundle_of files requested previous =
  match Server_gap.normalize_artifact_files files with
  | Error response -> Error response
  | Ok files -> Server_gap.read_artifact_bundle files requested previous

let bundle_assets (bundle : Server_gap.artifact_bundle) = bundle.assets

let bundle_error_message response =
  match Json.parse response.Http_server.body with
  | Ok json -> (
      match Json.find "message" json with
      | Some (Json.String message) -> message
      | _ -> response.body)
  | Error _ -> response.body

(* artifact.ts requireSupport, checked before any prompt or
   upload; the providers it suggests need the chosen audience
   only when one was chosen. *)
let require_support (provider : Artifact_provider.provider) needs visibility
    chosen =
  let fits (item : Artifact_provider.provider) audience =
    (match audience with
     | None -> true
     | Some audience -> List.mem audience item.audiences)
    && List.for_all (fun need -> List.mem need item.capabilities) needs
  in
  if fits provider (Some visibility) then Ok ()
  else
    let lacks =
      List.filter
        (fun need -> not (List.mem need provider.capabilities))
        needs
      @
      if List.mem visibility provider.audiences then []
      else [ visibility ^ " artifacts" ]
    in
    let capable =
      List.filter
        (fun item -> fits item chosen)
        !artifact_providers.Artifact_provider.providers
    in
    Error
      (Printf.sprintf
         "Provider %s can't publish this artifact: it doesn't support %s. %s"
         provider.id (String.concat ", " lacks)
         (if capable = [] then "No active provider can."
          else
            "Active providers that can: "
            ^ String.concat ", "
                (List.map
                   (fun (item : Artifact_provider.provider) -> item.id)
                   capable)
            ^ "."))

let bundle_server_files (bundle : Server_gap.artifact_bundle) =
  bundle.server_files

let artifact_publish_input (env : env) ~bundle ~visibility ~destination
    ?receipt id title : Artifact_provider.publish_input =
  {
    Artifact_provider.id;
    title;
    entry = bundle.Server_gap.entry;
    visibility;
    destination;
    manifest = Server_gap.manifest_json bundle.manifest;
    assets = bundle_assets bundle;
    server_files = bundle_server_files bundle;
    receipt;
    session_id = Some env.session_id;
  }

(* node:buffer isUtf8, for Content inlining. *)
let is_utf8 text =
  let n = String.length text in
  let cont i = i < n && Char.code text.[i] land 0xc0 = 0x80 in
  let rec go i =
    if i >= n then true
    else
      let c = Char.code text.[i] in
      if c < 0x80 then go (i + 1)
      else if c >= 0xc2 && c <= 0xdf then cont (i + 1) && go (i + 2)
      else if c = 0xe0 then
        i + 1 < n
        && Char.code text.[i + 1] >= 0xa0
        && Char.code text.[i + 1] <= 0xbf
        && cont (i + 2) && go (i + 3)
      else if c >= 0xe1 && c <= 0xec then
        cont (i + 1) && cont (i + 2) && go (i + 3)
      else if c = 0xed then
        i + 1 < n
        && Char.code text.[i + 1] >= 0x80
        && Char.code text.[i + 1] <= 0x9f
        && cont (i + 2) && go (i + 3)
      else if c >= 0xee && c <= 0xef then
        cont (i + 1) && cont (i + 2) && go (i + 3)
      else if c = 0xf0 then
        i + 1 < n
        && Char.code text.[i + 1] >= 0x90
        && Char.code text.[i + 1] <= 0xbf
        && cont (i + 2) && cont (i + 3) && go (i + 4)
      else if c >= 0xf1 && c <= 0xf3 then
        cont (i + 1) && cont (i + 2) && cont (i + 3) && go (i + 4)
      else if c = 0xf4 then
        i + 1 < n
        && Char.code text.[i + 1] >= 0x80
        && Char.code text.[i + 1] <= 0x8f
        && cont (i + 2) && cont (i + 3) && go (i + 4)
      else false
  in
  go 0

(* Artifact.Info (schema/artifact.ts): id, provider, sessionID?,
   title, entry, url, visibility?, time. *)
let artifact_info_json ~id (record : artifact_record) =
  Json.Object
    ([
       ("id", Json.String id);
       ("provider", Json.String record.provider);
     ]
    @ (match record.session_id with
      | Some session_id -> [ ("sessionID", Json.String session_id) ]
      | None -> [])
    @ [
        ("title", Json.String record.title);
        ("entry", Json.String record.entry);
        ("url", Json.String record.url);
        ("visibility", Json.String record.visibility);
        ( "time",
          Json.Object
            [
              ("created", Json.Number (Int64.to_string record.time_created));
              ("updated", Json.Number (Int64.to_string record.time_updated));
            ] );
      ])

let artifact_via_provider (env : env) path input =
  let non_local = function
    | Some (provider : Artifact_provider.provider)
      when provider.id <> "local" ->
        Some provider
    | _ -> None
  in
  let provider_failed (provider : Artifact_provider.provider) message =
    fail
      (Printf.sprintf "Artifact provider %s failed: %s" provider.id message)
  in
  let record_of (provider : Artifact_provider.provider) ~title ~url ~entry
      ~visibility ~destination ~existing ~receipt
      (bundle : Server_gap.artifact_bundle) : artifact_record =
    let now = Message.now_ms () in
    {
      provider = provider.Artifact_provider.id;
      title;
      url;
      entry;
      visibility;
      destination;
      session_id = Some env.session_id;
      time_created =
        (match existing with
         | Some record -> record.time_created
         | None -> now);
      time_updated = now;
      files = bundle.published;
      manifest = Server_gap.manifest_json bundle.manifest;
      receipt =
        (match receipt with
         | Some _ as receipt -> receipt
         | None -> (
             match existing with
             | Some record -> record.receipt
             | None -> None));
    }
  in
  match path with
  | "opencode.artifact_create" -> (
      match non_local (artifact_provider_for input) with
      | None -> None
      | Some provider -> (
          match artifact_source env input with
          | Error message -> Some (fail message)
          | Ok (files, _complete) ->
              let title =
                String.trim
                  (Option.value (string_field input "title") ~default:"")
              in
              if title = "" then
                Some (fail "Artifact title must not be empty")
              else
                Some
                  (match
                     artifact_bundle_of files (string_field input "entry")
                       None
                   with
                   | Error response -> fail (bundle_error_message response)
                   | Ok bundle -> (
                       let chosen = string_field input "visibility" in
                       let visibility =
                         Option.value chosen
                           ~default:provider.default_audience
                       in
                       match
                         require_support provider bundle.needs visibility
                           chosen
                       with
                       | Error message -> fail message
                       | Ok () -> (
                           let id =
                             "art_" ^ Message.Identifier.ascending ()
                           in
                           match
                             destination_of provider
                               {
                                 Artifact_provider.id;
                                 title;
                                 receipt = None;
                               }
                           with
                           | Error message -> fail message
                           | Ok destination -> (
                               match
                                 authorize_publish provider ~destination
                                   ~visibility
                                   ~title:
                                     (Option.value
                                        (string_field input "title")
                                        ~default:"")
                               with
                               | Error message -> fail message
                               | Ok () -> (
                                   match
                                     provider.create
                                       (artifact_publish_input env ~bundle
                                          ~visibility ~destination id title)
                                   with
                                   | Error message ->
                                       provider_failed provider message
                                   | Ok published ->
                                       let url =
                                         Option.value published.url
                                           ~default:
                                             ("/api/experimental/artifacts/"
                                             ^ id ^ "/view/")
                                       in
                                       let record =
                                         record_of provider ~title ~url
                                           ~entry:bundle.entry ~visibility
                                           ~destination ~existing:None
                                           ~receipt:published.receipt
                                           bundle
                                       in
                                       artifact_record_save id record;
                                       ok
                                         ~output:
                                           (message_of_json
                                              (artifact_info_json ~id record))
                                         (Tool_namespace
                                          .artifact_published_content ~title
                                            ~id ~provider:provider.id ~url)
                                   )))))))
  | "opencode.artifact_update" -> (
      let id = Option.value (string_field input "id") ~default:"" in
      match non_local (artifact_provider_for_id id) with
      | None -> None
      | Some provider -> (
          match artifact_source env input with
          | Error message -> Some (fail message)
          | Ok (files, complete) ->
              let existing = artifact_record_load id in
              let title =
                match string_field input "title" with
                | Some title -> String.trim title
                | None -> (
                    match existing with
                    | Some record -> record.title
                    | None -> id)
              in
              if title = "" then
                Some (fail "Artifact title must not be empty")
              else
                Some
                  (match Server_gap.normalize_artifact_files files with
                   | Error response -> fail (bundle_error_message response)
                   | Ok supplied -> (
                       (* Omitted files a read leaves out are kept
                          from the snapshot into the same layout,
                          unless the publish is complete (a
                          directory), when the files are the whole
                          artifact. *)
                       let previous =
                         match existing with
                         | Some record -> record.files
                         | None -> []
                       in
                       let existing_manifest =
                         match existing with
                         | Some record ->
                             Server_gap.manifest_of_json
                               (Some record.manifest)
                         | None -> Server_gap.empty_manifest
                       in
                       let snapshot_entry =
                         match (existing, existing_manifest.assets) with
                         | Some record, Some assets ->
                             assets ^ "/" ^ record.entry
                         | Some record, None -> record.entry
                         | None, _ -> ""
                       in
                       let _, omitted =
                         Server_gap.inline_artifact_files previous
                           snapshot_entry
                       in
                       let same_layout =
                         match
                           List.assoc_opt
                             Server_gap.artifact_manifest_file supplied
                         with
                         | None ->
                             not
                               (List.mem_assoc
                                  Server_gap.artifact_manifest_file previous)
                         | Some raw -> (
                             List.mem_assoc
                               Server_gap.artifact_manifest_file previous
                             && existing_manifest.assets <> None
                             &&
                             match Server_gap.read_artifact_manifest raw with
                             | Ok (manifest, _) ->
                                 manifest.assets = existing_manifest.assets
                             | Error _ -> false)
                       in
                       let carried =
                         if complete then []
                         else
                           List.filter
                             (fun (path, _) ->
                               same_layout
                               && List.mem_assoc path omitted
                               && (existing_manifest.assets = None
                                  || Server_gap.artifact_within
                                       (Option.value
                                          existing_manifest.assets
                                          ~default:"")
                                       path)
                               && not (List.mem_assoc path supplied))
                             previous
                       in
                       match
                         Server_gap.read_artifact_bundle
                           (carried @ supplied)
                           (string_field input "entry")
                           (match existing with
                            | Some record -> Some record.entry
                            | None -> None)
                       with
                       | Error response ->
                           fail (bundle_error_message response)
                       | Ok bundle -> (
                           let visibility =
                             match existing with
                             | Some record -> record.visibility
                             | None -> provider.default_audience
                           in
                           match
                             require_support provider bundle.needs
                               visibility (Some visibility)
                           with
                           | Error message -> fail message
                           | Ok () -> (
                               match
                                 destination_of provider
                                   {
                                     Artifact_provider.id;
                                     title;
                                     receipt =
                                       (match existing with
                                        | Some record -> record.receipt
                                        | None -> None);
                                   }
                               with
                               | Error message -> fail message
                               | Ok destination -> (
                                   match
                                     require_destination provider ~id
                                       existing destination
                                   with
                                   | Error message -> fail message
                                   | Ok destination -> (
                                       match
                                         authorize_publish provider
                                           ~destination ~visibility
                                           ~title:
                                             (Option.value
                                                (string_field input "title")
                                                ~default:id)
                                       with
                                       | Error message -> fail message
                                       | Ok () -> (
                                           match
                                             provider.update id
                                               (artifact_publish_input env
                                                  ~bundle ~visibility
                                                  ~destination
                                                  ?receipt:
                                                    (match existing with
                                                    | Some record ->
                                                        record.receipt
                                                    | None -> None)
                                                  id title)
                                           with
                                           | Error message ->
                                               provider_failed provider
                                                 message
                                           | Ok published ->
                                               let url =
                                                 Option.value published.url
                                                   ~default:
                                                     (match existing with
                                                      | Some record ->
                                                          record.url
                                                      | None ->
                                                          "/api/experimental/artifacts/"
                                                          ^ id ^ "/view/")
                                               in
                                               let record =
                                                 record_of provider ~title
                                                   ~url ~entry:bundle.entry
                                                   ~visibility ~destination
                                                   ~existing
                                                   ~receipt:
                                                     published.receipt
                                                   bundle
                                               in
                                               artifact_record_save id record;
                                               ok
                                                 ~output:
                                                   (message_of_json
                                                      (artifact_info_json ~id
                                                         record))
                                                 (Tool_namespace
                                                  .artifact_updated_content
                                                    ~title ~id ~url))))))))))
  | "opencode.artifact_read" -> (
      let id = Option.value (string_field input "id") ~default:"" in
      match non_local (artifact_provider_for_id id) with
      | None -> None
      | Some provider ->
          Some
            (let existing = artifact_record_load id in
             (* The live copy is read only where it was pinned;
                pinned elsewhere, the snapshot answers. *)
             let live =
               match existing with
               | None -> Some (provider.read id None)
               | Some record -> (
                   match
                     destination_of provider
                       {
                         Artifact_provider.id;
                         title = record.title;
                         receipt = record.receipt;
                       }
                   with
                   | Error message -> Some (Error message)
                   | Ok destination ->
                       if
                         record.destination = ""
                         || record.destination = destination
                       then Some (provider.read id record.receipt)
                       else None)
             in
             let snapshot =
               match existing with
               | Some record when record.files <> [] ->
                   Some (record, record.files, "snapshot")
               | _ -> None
             in
             let result =
               match live with
               | Some (Ok live_files) -> (
                   match existing with
                   | None ->
                       Ok
                         ( {
                             provider = provider.id;
                             title = id;
                             url = "";
                             entry = "index.html";
                             visibility = provider.default_audience;
                             destination = "";
                             session_id = None;
                             time_created = 0L;
                             time_updated = 0L;
                             files = live_files;
                             manifest =
                               Server_gap.manifest_json
                                 Server_gap.empty_manifest;
                             receipt = None;
                           },
                           live_files,
                           "live" )
                   | Some record ->
                       (* Live assets replace the public ones;
                          artifact.json and the server files stay
                          from the snapshot, which is refreshed. *)
                       let manifest =
                         Server_gap.manifest_of_json (Some record.manifest)
                       in
                       let kept =
                         List.filter
                           (fun (path, _) ->
                             path = Server_gap.artifact_manifest_file
                             ||
                             match manifest.assets with
                             | Some assets ->
                                 not
                                   (Server_gap.artifact_within assets path)
                             | None -> false)
                           record.files
                       in
                       let live_published =
                         match manifest.assets with
                         | Some assets ->
                             List.map
                               (fun (path, content) ->
                                 (assets ^ "/" ^ path, content))
                               live_files
                         | None -> live_files
                       in
                       let files = kept @ live_published in
                       let record = { record with files } in
                       artifact_record_save id record;
                       Ok (record, files, "live"))
               | Some (Error message) -> (
                   match snapshot with
                   | Some found -> Ok found
                   | None -> Error message)
               | None -> (
                   match snapshot with
                   | Some found -> Ok found
                   | None ->
                       Error
                         (Printf.sprintf "Artifact provider not found: %s"
                            provider.id))
             in
             match result with
             | Error message ->
                 if
                   String.length message >= 16
                   && String.sub message 0 16 = "Artifact provide"
                 then fail message
                 else provider_failed provider message
             | Ok (record, files, source) ->
                 let manifest =
                   Server_gap.manifest_of_json (Some record.manifest)
                 in
                 let entry =
                   match manifest.assets with
                   | Some assets -> assets ^ "/" ^ record.entry
                   | None -> record.entry
                 in
                 let inlined, omitted =
                   Server_gap.inline_artifact_files files entry
                 in
                 let omitted_pairs =
                   List.map
                     (fun (path, size) ->
                       ( path,
                         Option.value (Json.as_int size) ~default:0 ))
                     omitted
                 in
                 let content =
                   Json.Object
                     [
                       ("info", artifact_info_json ~id record);
                       ("files", Json.Object inlined);
                       ("omitted", Json.Object omitted);
                       ("source", Json.String source);
                     ]
                 in
                 ok ~output:(message_of_json content)
                   (Tool_namespace.artifact_read_content ~title:record.title
                      ~id ~file_count:(List.length inlined)
                      ~omitted:omitted_pairs)))
  | "opencode.artifact_delete" -> (
      let id = Option.value (string_field input "id") ~default:"" in
      match non_local (artifact_provider_for_id id) with
      | None -> None
      | Some provider ->
          Some
            (let existing = artifact_record_load id in
             match
               destination_of provider
                 {
                   Artifact_provider.id;
                   title =
                     (match existing with
                      | Some record -> record.title
                      | None -> id);
                   receipt =
                     (match existing with
                      | Some record -> record.receipt
                      | None -> None);
                 }
             with
             | Error message -> fail message
             | Ok destination -> (
                 match require_destination provider ~id existing destination with
                 | Error message -> fail message
                 | Ok _ -> (
                     match
                       provider.delete id
                         (match existing with
                          | Some record -> record.receipt
                          | None -> None)
                     with
                     | Error message -> provider_failed provider message
                     | Ok () ->
                         artifact_record_remove id;
                         ok
                           ~output:
                             (Message.Object
                                [
                                  ("id", Message.String id);
                                  ("deleted", Message.Bool true);
                                ])
                           (Tool_namespace.artifact_deleted_content id)))))
  | _ -> None

let artifact env path input =
  match artifact_via_provider env path input with
  | Some outcome -> outcome
  | None -> (
  match path with
  | "opencode.artifact_create" -> (
      match artifact_source env input with
      | Error message -> fail message
      | Ok (files, _complete) -> (
          match
            server_call env ~operation:"experimental.artifacts.create"
              ~body:(artifact_body env input files)
              Server_gap.artifact_handler
          with
          | Error message -> fail message
          | Ok info ->
              let field name =
                match Json.find name info with
                | Some (Json.String value) -> value
                | _ -> ""
              in
              ok ~output:(message_of_json info)
                (Tool_namespace.artifact_published_content
                   ~title:(field "title") ~id:(field "id")
                   ~provider:(field "provider") ~url:(field "url"))))
  | "opencode.artifact_read" -> (
      let id = Option.value (string_field input "id") ~default:"" in
      match
        server_call env ~operation:"experimental.artifacts.get"
          ~params:[ ("artifactID", id) ] Server_gap.artifact_handler
      with
      | Error message -> fail message
      | Ok content ->
          let info =
            Option.value (Json.find "info" content) ~default:(Json.Object [])
          in
          let field name =
            match Json.find name info with
            | Some (Json.String value) -> value
            | _ -> ""
          in
          let file_count =
            match Json.find "files" content with
            | Some (Json.Object fields) -> List.length fields
            | _ -> 0
          in
          let omitted =
            match Json.find "omitted" content with
            | Some (Json.Object fields) ->
                List.map
                  (fun (path, bytes) ->
                    ( path,
                      Option.value (Json.as_int bytes) ~default:0 ))
                  fields
            | _ -> []
          in
          ok ~output:(message_of_json content)
            (Tool_namespace.artifact_read_content ~title:(field "title")
               ~id:(field "id") ~file_count ~omitted))
  | "opencode.artifact_update" -> (
      let id = Option.value (string_field input "id") ~default:"" in
      match artifact_source env input with
      | Error message -> fail message
      | Ok (files, complete) -> (
          match
            server_call env ~operation:"experimental.artifacts.update"
              ~params:[ ("artifactID", id) ]
              ~body:(artifact_body ~complete env input files)
              Server_gap.artifact_handler
          with
          | Error message -> fail message
          | Ok info ->
              let field name =
                match Json.find name info with
                | Some (Json.String value) -> value
                | _ -> ""
              in
              ok ~output:(message_of_json info)
                (Tool_namespace.artifact_updated_content ~title:(field "title")
                   ~id:(field "id") ~url:(field "url"))))
  | "opencode.artifact_delete" -> (
      let id = Option.value (string_field input "id") ~default:"" in
      match
        server_call env ~operation:"experimental.artifacts.delete"
          ~params:[ ("artifactID", id) ] Server_gap.artifact_handler
      with
      | Error message -> fail message
      | Ok _ ->
          ok
            ~output:
              (Message.Object
                 [ ("id", Message.String id); ("deleted", Message.Bool true) ])
            (Tool_namespace.artifact_deleted_content id))
  | _ -> fail ("Unknown artifact tool: " ^ path))

(* ---------- automation ---------- *)

(* View (tool/plugin/automation.ts toView): Info with times
   rendered as ISO strings in the automation's timezone (UTC ISO
   when the zone is unknown) and no Info-only fields. *)
let automation_time tz value =
  let ms =
    match value with
    | Some (Json.Number _ as number) -> Json.as_float number
    | Some (Json.String text) ->
        Option.map float_of_int (Identity.parse_iso8601_ms text)
    | _ -> None
  in
  match ms with
  | None -> None
  | Some ms ->
      let seconds = ms /. 1000. in
      let millis = int_of_float (mod_float ms 1000.) in
      let zone_file = "/usr/share/zoneinfo/" ^ tz in
      let valid =
        tz <> ""
        && (not (String.contains tz '.'))
        && Sys.file_exists zone_file
      in
      let previous = Sys.getenv_opt "TZ" in
      let restore () =
        match previous with
        | Some value -> Unix.putenv "TZ" value
        | None -> Unix.putenv "TZ" "UTC"
      in
      let rendered =
        if not valid then begin
          Unix.putenv "TZ" "UTC";
          let tm = Unix.gmtime seconds in
          Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02d.%03dZ"
            (tm.Unix.tm_year + 1900) (tm.Unix.tm_mon + 1) tm.Unix.tm_mday
            tm.Unix.tm_hour tm.Unix.tm_min tm.Unix.tm_sec millis
        end
        else begin
          Unix.putenv "TZ" tz;
          let tm = Unix.localtime seconds in
          Unix.putenv "TZ" "UTC";
          let wall, _ = Unix.mktime tm in
          let offset = int_of_float (wall -. seconds) in
          let sign = if offset < 0 then "-" else "+" in
          let offset = abs offset in
          Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02d.%03d%s%02d:%02d"
            (tm.Unix.tm_year + 1900) (tm.Unix.tm_mon + 1) tm.Unix.tm_mday
            tm.Unix.tm_hour tm.Unix.tm_min tm.Unix.tm_sec millis sign
            (offset / 3600) (offset mod 3600 / 60)
        end
      in
      restore ();
      Some (Json.String rendered)

let automation_view item =
  let field name = Json.find name item in
  let tz =
    match field "tz" with Some (Json.String tz) -> tz | _ -> "UTC"
  in
  let action =
    match field "action" with
    | Some (Json.Object fields) as action -> (
        match List.assoc_opt "type" fields with
        | Some (Json.String "prompt")
          when List.assoc_opt "to" fields = None -> (
            (* Stored prompt actions always carry [to]; fill the
               create default from the owning session. *)
            match field "sessionID" with
            | Some (Json.String session_id) ->
                Some
                  (Json.Object
                     (fields
                     @ [
                         ( "to",
                           Json.Object
                             [ ("session", Json.String session_id) ] );
                       ]))
            | _ -> action)
        | _ -> action)
    | other -> other
  in
  let expires =
    match field "expires" with
    | Some _ as value -> value
    | None -> field "expiresAt"
  in
  Json.Object
    (List.filter_map
       (fun (name, value) ->
         Option.map (fun value -> (name, value)) value)
       [
         ("id", field "id");
         ("name", field "name");
         ("trigger", field "trigger");
         ("tz", field "tz");
         ("action", action);
         ("status", field "status");
         ("nextDueAt", automation_time tz (field "nextDueAt"));
         ("expires", automation_time tz expires);
         ( "timeout",
           match field "timeout" with
           | Some (Json.String _ as value) -> Some value
           | _ -> None );
         ("runCount", field "runCount");
         ("lastRunAt", automation_time tz (field "lastRunAt"));
         ("lastOutcome", field "lastOutcome");
         ("lastOutput", field "lastOutput");
         ( "state",
           match field "state" with
           | Some Json.Null -> None
           | other -> other );
       ])


let automation env path input =
  let caller_session = Session_store.get env.store env.session_id in
  match caller_session with
  | None -> fail (session_not_found env.session_id)
  | Some caller_session ->
    ensure_server_flags env;
    if
      not
        (Server_gap.automations_enabled_for env.server_state
           caller_session.Session.location.directory)
    then
      fail
        "Automations are disabled. Set automations to true in config to \
         enable them."
    else
    let project_id = caller_session.Session.projectID in
    let owned id =
      let items = !(Server_gap.collection env.server_state "automation") in
      List.find_opt
        (fun item ->
          (match Json.find "id" item with
          | Some (Json.String value) -> value = id
          | _ -> false)
          &&
          match Json.find "projectID" item with
          | Some (Json.String value) -> value = project_id
          | _ -> true)
        items
    in
    let changed verb result =
      match result with
      | Error message -> fail message
      | Ok info ->
          let view = automation_view info in
          ok ~output:(message_of_json view)
            (Tool_namespace.automation_changed_content verb
               (message_of_json view))
    in
    match path with
    | "automation.create" ->
        (* Create body is the input plus sessionID only; the
           service derives directory/project from the session. *)
        let body =
          match json_of_message input with
          | Json.Object fields ->
              Json.Object
                (fields @ [ ("sessionID", Json.String env.session_id) ])
          | other -> other
        in
        env.server_state.Server_gap.project_id <- project_id;
        env.server_state.Server_gap.directory <-
          caller_session.Session.location.directory;
        changed "Created"
          (server_call env ~operation:"experimental.automation.create" ~body
             Server_gap.automation_handler)
    | "automation.list" ->
        let items =
          !(Server_gap.collection env.server_state "automation")
          |> List.filter (fun item ->
                 match Json.find "projectID" item with
                 | Some (Json.String value) -> value = project_id
                 | _ -> true)
          |> List.map automation_view
        in
        let now = now_iso () in
        ok
          ~output:
            (message_of_json
               (Json.Object
                  [
                    ("now", Json.String now);
                    ("automations", Json.Array items);
                  ]))
          (Tool_namespace.automation_list_content ~now
             (List.map message_of_json items))
    | "automation.update" | "automation.pause" | "automation.resume"
    | "automation.delete" -> (
        let id = Option.value (string_field input "id") ~default:"" in
        match owned id with
        | None -> fail ("Automation not found: " ^ id)
        | Some _ -> (
            match path with
            | "automation.update" ->
                changed "Updated"
                  (server_call env
                     ~operation:"experimental.automation.update"
                     ~params:[ ("automationID", id) ]
                     ~body:(json_of_message input)
                     Server_gap.automation_handler)
            | "automation.pause" ->
                changed "Paused"
                  (server_call env ~operation:"experimental.automation.pause"
                     ~params:[ ("automationID", id) ]
                     Server_gap.automation_handler)
            | "automation.resume" ->
                changed "Resumed"
                  (server_call env
                     ~operation:"experimental.automation.resume"
                     ~params:[ ("automationID", id) ]
                     Server_gap.automation_handler)
            | _ -> (
                match
                  server_call env ~operation:"experimental.automation.delete"
                    ~params:[ ("automationID", id) ]
                    Server_gap.automation_handler
                with
                | Error message -> fail message
                | Ok _ ->
                    ok
                      ~output:
                        (Message.Object
                           [
                             ("id", Message.String id);
                             ("removed", Message.Bool true);
                           ])
                      (Tool_namespace.automation_deleted_content id))))
    | _ -> fail ("Unknown automation tool: " ^ path)

(* ---------- machine ---------- *)

let machine_registry env =
  ensure_server_flags env;
  Server_gap.registry_of env.server_state

let split_machine_path path =
  match Tool_namespace.machine_of_path path with
  | Some machine ->
      let rest =
        String.sub path (String.length machine + 1)
          (String.length path - String.length machine - 1)
      in
      (Some machine, rest)
  | None ->
      let rest =
        if String.starts_with ~prefix:"local:" path then
          String.sub path 6 (String.length path - 6)
        else path
      in
      (None, rest)

let expand_remote_home connection path =
  if path = "~" || String.starts_with ~prefix:"~/" path then
    let home = connection.Machine_link.hello.home in
    if path = "~" then home
    else home ^ String.sub path 1 (String.length path - 1)
  else path

(* Resolved resource: relative inside the working directory,
   absolute outside, machine:<absolute> on a machine. *)
let machine_resource env machine absolute =
  match machine with
  | Some name -> name ^ ":" ^ absolute
  | None ->
      if Tool_read.contains ~root:env.directory absolute then
        if absolute = env.directory then "."
        else
          String.sub absolute
            (String.length env.directory + 1)
            (String.length absolute - String.length env.directory - 1)
      else absolute

let read_side env machine path =
  match machine with
  | None ->
      let absolute = resolve_path ~base:env.directory path in
      let resource = machine_resource env None absolute in
      if not (Sys.file_exists absolute) then
        (* Missing source is the outer wrapper, not a refusal. *)
        Error (false, resource)
      else if is_dir absolute then
        Error
          (true, Printf.sprintf "Source %s is a directory, not a file." resource)
      else
        let ic = open_in_bin absolute in
        let content = really_input_string ic (in_channel_length ic) in
        close_in ic;
        Ok (absolute, resource, content)
  | Some name -> (
      let registry = machine_registry env in
      match Machine_link.connection_of registry name with
      | None -> Error (false, name ^ ":" ^ path)
      | Some connection -> (
          let absolute = expand_remote_home connection path in
          let resource = machine_resource env (Some name) absolute in
          match Machine_link.remote_read connection absolute with
          | Ok (_, content) -> Ok (absolute, resource, content)
          | Error _ -> Error (false, resource)))

let write_side env machine path content =
  match machine with
  | None ->
      let absolute = resolve_path ~base:env.directory path in
      let resource = machine_resource env None absolute in
      let directory = Filename.dirname absolute in
      if not (is_dir directory) then
        Error
          ( true,
            Printf.sprintf "Destination directory for %s does not exist."
              resource )
      else if is_dir absolute then
        Error
          ( true,
            Printf.sprintf "Destination %s is a directory, not a file."
              resource )
      else
        let temporary =
          Filename.concat directory
            (".opencode-copy-" ^ Message.Identifier.ascending () ^ ".tmp")
        in
        let oc = open_out_bin temporary in
        output_string oc content;
        close_out oc;
        Unix.rename temporary absolute;
        Ok (absolute, resource)
  | Some name -> (
      let registry = machine_registry env in
      match Machine_link.connection_of registry name with
      | None -> Error (false, name ^ ":" ^ path)
      | Some connection -> (
          let absolute = expand_remote_home connection path in
          let resource = machine_resource env (Some name) absolute in
          match
            Machine_link.remote_write connection absolute ~mode:"write" content
          with
          | Ok () -> Ok (absolute, resource)
          | Error _ -> Error (false, resource)))

let remove_side env machine absolute =
  match machine with
  | None -> (try Sys.remove absolute with _ -> ())
  | Some name -> (
      let registry = machine_registry env in
      match Machine_link.connection_of registry name with
      | None -> ()
      | Some connection ->
          ignore
            (Machine_link.fs_call connection
               [
                 ("type", Json.String "fs.remove");
                 ("path", Json.String absolute);
               ]))

let machine_transfer env ~move input =
  let from = Option.value (string_field input "from") ~default:"" in
  let to_ = Option.value (string_field input "to") ~default:"" in
  match Tool_namespace.transfer_check ~from ~to_ with
  | Error message -> fail message
  | Ok () -> (
      let source_machine, source_path = split_machine_path from in
      let target_machine, target_path = split_machine_path to_ in
      let wrapper =
        Printf.sprintf "Unable to %s %s to %s"
          (if move then "move" else "copy")
          from to_
      in
      match read_side env source_machine source_path with
      | Error (true, message) -> fail message
      | Error (false, _) -> fail wrapper
      | Ok (source_absolute, source_resource, content) -> (
          match write_side env target_machine target_path content with
          | Error (true, message) -> fail message
          | Error (false, _) -> fail wrapper
          | Ok (_, target_resource) ->
              if move then remove_side env source_machine source_absolute;
              ok
                ~output:
                  (Message.Object
                     [
                       ("from", Message.String source_resource);
                       ("to", Message.String target_resource);
                     ])
                (Tool_namespace.transfer_content ~move
                   ~from:source_resource ~to_:target_resource)))

let machine env path input =
  match path with
  | "machine.list" ->
      let registry = machine_registry env in
      output_only
        (Json.Object [ ("machines", Machine_link.list_json registry) ])
  | "machine.copy" -> machine_transfer env ~move:false input
  | "machine.move" -> machine_transfer env ~move:true input
  | "machine.forward" -> (
      let port side =
        match List.assoc_opt side (fields input) with
        | Some value -> (string_field value "machine", int_field value "port")
        | None -> (None, None)
      in
      match (port "from", port "to") with
      | (Some from_machine, Some from_port), (Some to_machine, Some to_port) ->
          let registry = machine_registry env in
          if
            not
              (Machine_link.known registry from_machine
              && Machine_link.known registry to_machine)
          then fail "Unable to forward the port"
          else
            (match
               Machine_link.forward registry
                 ~from:(from_machine, from_port) ~to_:(to_machine, to_port)
             with
             | Ok id ->
                 ok
                   ~output:(Message.Object [ ("id", Message.String id) ])
                   (Tool_namespace.forward_content ~from_machine ~from_port
                      ~to_machine ~to_port ~id)
             | Error _ -> fail "Unable to forward the port")
      | _ -> fail "Unable to forward the port")
  | "machine.unforward" ->
      let id = Option.value (string_field input "id") ~default:"" in
      let removed = Machine_link.unforward (machine_registry env) id in
      ok
        ~output:(Message.Object [ ("removed", Message.Bool removed) ])
        (Json.to_string (Json.Object [ ("removed", Json.Bool removed) ]))
  | _ -> fail ("Unknown machine tool: " ^ path)

(* ---------- MCP resources / events ---------- *)

let mcp env path input =
  let registry = env.mcp () in
  let assert_leaf action resources save metadata =
    Permission.assert_leaf
      { Permission.action; resources; save; metadata }
  in
  match path with
  | "opencode.list_mcp_resources" -> (
      let servers =
        match string_field input "server" with
        | Some server -> [ server ]
        | None ->
            List.map
              (fun (state : Mcp_wiring.server_state) -> state.name)
              registry.servers
      in
      match
        assert_leaf "opencode_list_mcp_resources" servers (Some servers) []
      with
      | Error message -> fail message
      | Ok () -> (
          match string_field input "server" with
          | None ->
              let catalog = Mcp_wiring.resource_catalog registry in
              let catalog =
                {
                  Mcp_wiring.resources =
                    List.filter
                      (fun (resource : Mcp.resource) ->
                        Tool_namespace.mcp_visible resource.uri)
                      catalog.resources;
                  templates =
                    List.filter
                      (fun (template : Mcp.resource_template) ->
                        Tool_namespace.mcp_visible template.uri_template)
                      catalog.templates;
                }
              in
              output_only (Mcp_wiring.catalog_json catalog)
          | Some server -> (
              match Mcp_wiring.resources registry ~server with
              | Error message -> fail message
              | Ok catalog ->
                  let catalog =
                    {
                      Mcp_wiring.resources =
                        List.filter
                          (fun (resource : Mcp.resource) ->
                            Tool_namespace.mcp_visible resource.uri)
                          catalog.resources;
                      templates =
                        List.filter
                          (fun (template : Mcp.resource_template) ->
                            Tool_namespace.mcp_visible
                              template.uri_template)
                          catalog.templates;
                    }
                  in
                  output_only (Mcp_wiring.catalog_json catalog))))
  | "opencode.read_mcp_resource" -> (
      let server = Option.value (string_field input "server") ~default:"" in
      let uri = Option.value (string_field input "uri") ~default:"" in
      (* skill:// guard runs before the permission assert. *)
      let skill_guard =
        if String.starts_with ~prefix:"skill://" uri then
          let rest = String.sub uri 8 (String.length uri - 8) in
          match String.index_opt rest '/' with
          | Some slash when slash > 0 ->
              let id = String.sub rest 0 slash in
              if !skill_virtual id then
                Some
                  (Printf.sprintf
                     "%s is a file of skill %s, not an MCP resource. Read \
                      it with the read tool at that exact path."
                     uri id)
              else None
          | _ -> None
        else None
      in
      match skill_guard with
      | Some message -> fail message
      | None -> (
          match
            assert_leaf "opencode_read_mcp_resource"
              [ server ^ ":" ^ uri ]
              (Some [ server ^ ":*" ])
              [
                ("server", Message.String server);
                ("uri", Message.String uri);
              ]
          with
          | Error message -> fail message
          | Ok () -> (
              match Mcp_wiring.read_resource registry ~server ~uri with
              | Error message ->
                  fail
                    (Printf.sprintf "Unable to read MCP resource %s:%s: %s"
                       server uri message)
              | Ok None -> fail (Tool_namespace.mcp_not_connected server)
              | Ok (Some content) ->
                  let json = Mcp_wiring.resource_content_json content in
                  (* _meta is for MCP App hosts, not the model. *)
                  let strip_meta json =
                    match Json.find "contents" json with
                    | Some (Json.Array parts) ->
                        let parts =
                          List.map
                            (function
                              | Json.Object fields ->
                                  Json.Object
                                    (List.remove_assoc "_meta" fields)
                              | other -> other)
                            parts
                        in
                        (match json with
                        | Json.Object fields ->
                            Json.Object
                              (List.map
                                 (fun (key, value) ->
                                   if key = "contents" then
                                     (key, Json.Array parts)
                                   else (key, value))
                                 fields)
                        | other -> other)
                    | _ -> json
                  in
                  let output = strip_meta json in
                  (* Model content: text parts prefixed, media
                     blobs as file parts, other blobs omitted.
                     With no file part the runtime stringifies the
                     output; with one, content is the parts. *)
                  let parts =
                    List.concat_map
                      (function
                        | Mcp.Resource_text { uri; text; _ } ->
                            [
                              Message.ToolText
                                {
                                  text =
                                    Printf.sprintf "[Resource %s]\n%s" uri
                                      text;
                                };
                            ]
                        | Mcp.Resource_blob { uri; blob; mime_type; _ } -> (
                            match mime_type with
                            | Some mime
                              when List.mem
                                     (String.trim
                                        (match String.index_opt mime ';' with
                                         | Some i -> String.sub mime 0 i
                                         | None -> mime))
                                     [
                                       "image/png";
                                       "image/jpeg";
                                       "image/gif";
                                       "image/webp";
                                       "application/pdf";
                                     ] ->
                                [
                                  Message.ToolText
                                    {
                                      text =
                                        Printf.sprintf "[Resource %s (%s)]"
                                          uri mime;
                                    };
                                  Message.ToolFile
                                    {
                                      uri =
                                        "data:" ^ mime ^ ";base64," ^ blob;
                                      mime;
                                      name = None;
                                    };
                                ]
                            | _ -> []))
                      content.contents
                  in
                  let has_file =
                    List.exists
                      (function Message.ToolFile _ -> true | _ -> false)
                      parts
                  in
                  if has_file then begin
                    Permission.pending_tool_content := Some parts;
                    ok ~output:(message_of_json output) ""
                  end
                  else output_only output)))
  | "opencode.list_mcp_events" ->
      let server = Option.value (string_field input "server") ~default:"" in
      (match
         assert_leaf "opencode_list_mcp_events" [ server ] (Some [ server ])
           []
       with
       | Error message -> fail message
       | Ok () ->
           (* The replica's MCP client does not carry the events
              capability yet; an unconnected/unknown server gets
              the original refusal, a connected one an empty
              push list. *)
           (match Mcp_wiring.find registry server with
            | None -> fail (Tool_namespace.mcp_events_not_connected server)
            | Some entry ->
                if entry.Mcp_wiring.connection = None then
                  fail (Tool_namespace.mcp_events_not_connected server)
                else output_only (Json.Object [ ("events", Json.Array []) ])))
  | _ -> fail ("Unknown MCP tool: " ^ path)

(* ---------- dispatch ---------- *)

let handler env path input : outcome =
  match Tool_namespace.find_path path with
  | Some definition
    when not
           (Tool_namespace.enabled ~local:(fst !local_environment)
              ~local_id:(snd !local_environment) env.gates definition) ->
      fail (Tool_namespace.unavailable definition)
  | _ -> (
      match path with
      | "opencode.session.rename" -> rename env input
      | "opencode.session.move" -> move env input
      | "opencode.worktree_create" -> worktree_create env input
      | "opencode.worktree_list" -> worktree_list env
      | "opencode.worktree_remove" -> worktree_remove env input
      | "opencode.models" -> models env input
      | "opencode.session.create" -> session_create env input
      | "opencode.session.prompt" -> session_prompt env input
      | "opencode.session.search" -> (
          match session_search_fts env input with
          | Some outcome -> outcome
          | None -> session_search_memory env input)
      | "opencode.session.read" -> session_read env input
      | "opencode.session.interrupt" -> session_interrupt env input
      | "opencode.artifact_create" | "opencode.artifact_read"
      | "opencode.artifact_update" | "opencode.artifact_delete" ->
          artifact env path input
      | "opencode.list_mcp_resources" | "opencode.read_mcp_resource"
      | "opencode.list_mcp_events" ->
          mcp env path input
      | _ when String.starts_with ~prefix:"machine." path ->
          machine env path input
      | _ when String.starts_with ~prefix:"automation." path ->
          automation env path input
      | _ -> fail ("Unknown namespace tool: " ^ path))
