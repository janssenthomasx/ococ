(* The [subagent], [question] and [todowrite] tools, mirroring
   opencode's built-in tool plugins:
   - packages/core/src/tool/plugin/subagent.ts
     (+ session/subagent-depth.ts, tool/wait-guidance.ts)
   - packages/core/src/tool/plugin/question.ts
     (+ packages/schema/src/question.ts)
   - packages/core/src/tool/plugin/todo.ts
     (+ tool/todowrite.txt, the opt-in [todo] flag)

   All three register with codemode: false. Permission is asserted
   by the leaf, as in the original; [authorize] receives the exact
   request the leaf asserts and returns whether it is allowed.
   Session/agent/form/job services are injected: the child session
   is created in the Session_store, prompt admission and the
   background job start are callbacks, and the question form is an
   [ask] callback returning the form state. *)

type permission_request = {
  action : string;
  resources : string list;
  save : string list option;
}

let string_field name json =
  match Json.find name json with
  | Some (Json.String value) -> Ok value
  | Some _ -> Error (name ^ " must be a string")
  | None -> Error (name ^ " is required")

let optional_string_field name json =
  match Json.find name json with
  | None -> Ok None
  | Some (Json.String value) -> Ok (Some value)
  | Some _ -> Error (name ^ " must be a string")

let ( let* ) = Result.bind

(* Effect Schema input issues (tool/runtime.ts formatInputIssues):
   (path, message) pairs, all collected (errors: "all"), with the
   formatter's wording: Missing key / Expected string / Expected
   boolean / Expected an array / Expected an object. *)
type issue = string * string

type failure = { message : string; type_ : string }

let failure ?(type_ = "tool.execution") message = { message; type_ }

(* A plain [Error] cause unwraps to type "unknown" in
   session/to-session-error.ts; a ToolFailure with no cause (or an
   empty-message tagged cause) stays "tool.execution". *)
let unknown_failure message = { message; type_ = "unknown" }

let validate_string issues fields path name =
  match List.assoc_opt name fields with
  | Some (Json.String value) -> Some value
  | Some _ ->
      issues := !issues @ [ (path, "Expected string") ];
      None
  | None ->
      issues := !issues @ [ (path, "Missing key") ];
      None

let validate_optional_string issues fields path name =
  match List.assoc_opt name fields with
  | None -> None
  | Some (Json.String value) -> Some value
  | Some _ ->
      issues := !issues @ [ (path, "Expected string") ];
      None

(* ---------- subagent ---------- *)

module Subagent = struct
  let name = "subagent"

  let id = "opencode.tool.subagent"

  let codemode = false

  (* experimental.subagent_depth default (session/subagent-depth.ts). *)
  let default_depth_limit = 2

  (* experimental.subagent_depth from config: a non-negative
     integer overrides the default; anything else (absent,
     malformed, negative) keeps it. Config decoding already
     drops invalid values, this is the read side. *)
  let depth_limit_of_experimental = function
    | Some (Json.Object fields) -> (
        match List.assoc_opt "subagent_depth" fields with
        | Some value -> (
            match Json.as_int value with
            | Some limit when limit >= 0 -> limit
            | _ -> default_depth_limit)
        | None -> default_depth_limit)
    | _ -> default_depth_limit

  type input = {
    agent : string;
    description : string;
    prompt : string;
    model : string option;
    session_id : string option;
  }

  type output = { session_id : string; status : string; output : string }

  type result = { output : output; content : string; metadata : Json.t }

  (* Input schema field descriptions, verbatim. *)
  let field_descriptions =
    [
      ( "agent",
        "The type of specialized agent to use for this task. If the user \
         asks for a subagent by a name that is not one of the available \
         subagents, they most likely mean a model: pick a suitable agent \
         and pass the name through the model parameter instead." );
      ("description", "A short 3-5 word label for the task, displayed to the user");
      ("prompt", "The task for the subagent to perform");
      ( "model",
        "NEVER set this unless the user explicitly asks for a particular \
         model or variant. It must be a chat model; image and decision \
         models can't run subagents. The value is written as \
         \"providerID/modelID\", or \"providerID/modelID#variant\" to \
         include a variant. Do not guess the ID: look the model up with \
         the models tool, filtering to your own provider first." );
      ( "sessionID",
        "Send a follow-up to an existing subagent, running or finished. \
         Omit to start a new one." );
    ]

  let description ?(wait = false) ?(join = false) () =
    String.concat "\n"
      [
        "Spawns an agent in a child session to work on the specified task.";
        (if join then
           "Subagents always run in the background: the call returns \
            immediately with a sessionID, and you receive a \
            `<background-result kind=\"subagent\">` message when the child \
            goes idle."
         else
           "Subagents always run in the background: the call returns \
            immediately with a sessionID, and you receive a \
            `<background-result kind=\"subagent\">` message each time the \
            child goes idle, including after later work.");
        (if wait then
           "Keep working on non-overlapping tasks, or call `wait` when you \
            have nothing else to do. Do not sleep, poll, or proactively \
            check on the child's progress."
         else
           "Keep working on non-overlapping tasks, or briefly tell the user \
            what you launched and end your response. Do not sleep, poll, or \
            proactively check on the child's progress.");
        "New child sessions start with fresh context, so include all \
         relevant context and instructions when you don't pass a sessionID.";
        "Pass the returned sessionID to continue that specific child \
         conversation. A follow-up to a running child joins its current \
         run.";
      ]

  let background_result ?(wait = false) ?(join = false) session_id =
    {
      session_id;
      status = "running";
      output =
        String.concat "\n"
          [
            (if join then
               Printf.sprintf
                 "The subagent is working in the background (sessionID: %s). \
                  You will receive a <background-result kind=\"subagent\"> \
                  message when it goes idle."
                 session_id
             else
               Printf.sprintf
                 "The subagent is working in the background (sessionID: %s). \
                  You will receive a <background-result kind=\"subagent\"> \
                  message when it goes idle, and again after each later \
                  round of work."
                 session_id);
            "DO NOT sleep, poll, proactively check on its progress, or \
             duplicate this subagent's work.";
            (if wait then
               "Keep working on other tasks, or call `wait` when you have \
                nothing else to do."
             else
               "Work on non-overlapping tasks, or briefly tell the user \
                what you launched and end your response.");
            "To send it follow-ups or change its instructions while it \
             runs, call subagent again with this sessionID.";
          ];
    }

  (* The execute.before hook: empty model/sessionID are deleted. *)
  let normalize_input input =
    {
      input with
      model =
        (match input.model with Some "" -> None | model -> model);
      session_id =
        (match input.session_id with Some "" -> None | id -> id);
    }

  (* Input schema decode with Effect issue paths/messages. The
     execute.before hook deletes empty model/sessionID before
     decoding, so "" is absent here; sessionID is SessionSchema.ID
     (a string starting with "ses"). *)
  let validate json =
    match json with
    | Json.Object fields ->
        let issues = ref [] in
        let agent = validate_string issues fields "agent" "agent" in
        let description =
          validate_string issues fields "description" "description"
        in
        let prompt = validate_string issues fields "prompt" "prompt" in
        let model =
          match validate_optional_string issues fields "model" "model" with
          | Some "" -> None
          | model -> model
        in
        let session_id =
          match
            validate_optional_string issues fields "sessionID" "sessionID"
          with
          | Some "" -> None
          | Some id
            when not
                   (String.length id >= 3 && String.sub id 0 3 = "ses") ->
              issues :=
                !issues
                @ [ ("sessionID", "Expected a string starting with \"ses\"") ];
              None
          | session_id -> session_id
        in
        (match (!issues, agent, description, prompt) with
        | [], Some agent, Some description, Some prompt ->
            Ok { agent; description; prompt; model; session_id }
        | _ -> Error !issues)
    | _ -> Error [ ("root", "Expected an object") ]

  let input_of_json json =
    match validate json with
    | Ok input -> Ok input
    | Error ((path, message) :: _) -> Error (path ^ ": " ^ message)
    | Error [] -> Error "invalid input"

  let output_to_json output =
    Json.Object
      [
        ("sessionID", Json.String output.session_id);
        ("status", Json.String output.status);
        ("output", Json.String output.output);
      ]

  (* Session context hook: append the available subagents (not
     primary, not hidden, not permission-denied for the selected
     agent), sorted by id, to the tool description. No available
     subagents leaves the description untouched. *)
  let available_description ~registry ~selected description =
    let available =
      Agent.list registry
      |> List.filter (fun (agent : Agent.info) ->
             agent.mode <> Agent.Primary && not agent.hidden
             && (Permission.evaluate
                   (Permission.from_rules [ selected.Agent.permissions ])
                   name agent.id)
                  .effect
                <> Permission.Deny)
      |> List.sort (fun (a : Agent.info) (b : Agent.info) ->
             String.compare a.id b.id)
    in
    match available with
    | [] -> description
    | _ ->
        String.concat "\n"
          (description :: "" :: "Available subagents:"
          :: List.map
               (fun (agent : Agent.info) ->
                 Printf.sprintf "- %s: %s" agent.id
                   (Option.value agent.description
                      ~default:
                        "This subagent should only be called when \
                         explicitly requested."))
               available)

  let permission_request (agent : Agent.info) =
    { action = name; resources = [ agent.id ]; save = Some [ agent.id ] }

  (* SubagentDepth.reached: the configured limit if another
     generation of children would exceed it. A missing ancestor
     stops the walk without reaching the limit. *)
  let depth_reached ~store ~limit parent =
    let rec go depth (current : Session.t) =
      if depth >= limit then Some limit
      else
        match current.parentID with
        | None -> None
        | Some parent_id -> (
            match Session_store.get store parent_id with
            | None -> None
            | Some next -> go (depth + 1) next)
    in
    go 0 parent

  let model_ref_of_agent (ref : Model_ref.t) : Message.model_ref =
    { id = ref.model_id; providerID = ref.provider_id; variant = ref.variant }

  (* A subagent is an independent conversation; don't implicitly
     inherit persistent reasoning. *)
  let inherited_model (parent : Session.t) =
    match parent.model with
    | Some ({ providerID = "openai"; variant = Some "persistent"; _ } as ref)
      ->
        Some { ref with variant = None }
    | model -> model

  type prompt_admission = {
    session_id : string;
    text : string;
    (* None: resume defaults (join the current run); Some false:
       admit only, the job's resume owns the start. *)
    resume : bool option;
  }

  type recovery = {
    parent_session_id : string;
    child_session_id : string;
    agent : string;
    description : string;
  }

  (* [switch] is sessions.switchAgent+switchModel for a continued
     child, [create_child] sessions.create; both injectable so
     their failure wording is testable. A create failure tagged
     FolderNotFound keeps its own message, any other create
     failure reads as the parent having vanished (subagent.ts). *)
  let execute_typed ~store ~agents ~authorize ~parent_session_id
      ?(depth_limit = default_depth_limit) ?(wait = false) ?(join = false)
      ?(resolve_model =
        fun input ->
          Result.map model_ref_of_agent (Model_ref.parse input))
      ?(is_running = fun _ -> false) ?(on_progress = fun _ -> ())
      ?(admit = fun _ -> Ok ()) ?(start_job = fun _ -> ())
      ?switch ?create_child input =
    let input = normalize_input input in
    match Session_store.get store parent_session_id with
    | None ->
        Error (failure ("Parent session not found: " ^ parent_session_id))
    | Some parent -> (
        match depth_reached ~store ~limit:depth_limit parent with
        | Some limit ->
            Error
              (failure
                 (Printf.sprintf
                    "Subagent depth limit reached (%d). Increase \
                     \"experimental.subagent_depth\" to allow nested \
                     subagents."
                    limit))
        | None -> (
            match Agent.get agents input.agent with
            | None -> Error (failure ("Unknown agent: " ^ input.agent))
            | Some agent when agent.mode = Agent.Primary ->
                Error
                  (failure
                     (Printf.sprintf "Agent %s cannot run as a subagent"
                        input.agent))
            | Some agent ->
                if not (authorize (permission_request agent)) then
                  Error
                    (failure ~type_:"permission.rejected"
                       ("Subagent denied: " ^ agent.id))
                else
                  let existing =
                    match input.session_id with
                    | None -> Ok None
                    | Some session_id -> (
                        match Session_store.get store session_id with
                        | None ->
                            Error
                              (failure
                                 ("Subagent session not found: " ^ session_id))
                        | Some session -> Ok (Some session))
                  in
                  let* existing = existing in
                  match existing with
                  | Some session
                    when session.Session.parentID <> Some parent_session_id ->
                      Error
                        (failure
                           (Printf.sprintf
                              "Session %s is not a child of the current \
                               session"
                              session.id))
                  | _ ->
                      let* override =
                        match input.model with
                        | None -> Ok None
                        | Some model ->
                            resolve_model model
                            |> Result.map Option.some
                            |> Result.map_error failure
                      in
                      (* Continuing with a different agent switches the
                         child; an explicit model wins over the agent's
                         configured model, which wins over the
                         inherited one. *)
                      let* () =
                        match existing with
                        | None -> Ok ()
                        | Some session ->
                            let switched = session.agent <> Some agent.id in
                            let model =
                              match override with
                              | Some _ as model -> model
                              | None when switched ->
                                  Option.map model_ref_of_agent agent.model
                              | None -> None
                            in
                            let switch =
                              match switch with
                              | Some switch -> switch
                              | None ->
                                  fun session ~agent_id ~model ->
                                    if switched then
                                      session.Session.agent <- Some agent_id;
                                    (match model with
                                    | Some model ->
                                        session.Session.model <- Some model
                                    | None -> ());
                                    Session.touch session;
                                    Ok ()
                            in
                            if not switched && model = None then Ok ()
                            else
                              switch session ~agent_id:agent.id ~model
                              |> Result.map_error (fun _ ->
                                     unknown_failure
                                       ("Failed to switch subagent session: "
                                       ^ session.id))
                      in
                      let model =
                        match override with
                        | Some _ as model -> model
                        | None -> (
                            match agent.model with
                            | Some ref -> Some (model_ref_of_agent ref)
                            | None -> inherited_model parent)
                      in
                      let child =
                        match existing with
                        | Some session -> Ok session
                        | None -> (
                            let created =
                              match create_child with
                              | Some create_child -> create_child ()
                              | None ->
                                  Session_store.create store
                                    ~parentID:parent_session_id
                                    ~agent:agent.id ?model
                                    ~title:input.description ()
                                  |> Result.map_error (fun _ -> `Other "")
                            in
                            created
                            |> Result.map_error (function
                                 | `Folder_not_found message ->
                                     unknown_failure message
                                 | `Other _ ->
                                     unknown_failure
                                       ("Parent session not found: "
                                       ^ parent_session_id)))
                      in
                      let* child = child in
                      let running =
                        existing <> None && is_running child.id
                      in
                      on_progress child.id;
                      let admission =
                        {
                          session_id = child.id;
                          text =
                            (if existing = None then
                               "You are a subagent spawned by another \
                                session.\n"
                               ^ input.prompt
                             else input.prompt);
                          resume = (if running then None else Some false);
                        }
                      in
                      let* () =
                        admit admission
                        |> Result.map_error (fun _ ->
                               unknown_failure
                                 ("Failed to prompt subagent: " ^ child.id))
                      in
                      (* The admitted prompt is the child's user
                         message; delivery/execution is the job's. *)
                      ignore
                        (Session_store.append_message store child.id
                           (Message.user admission.text));
                      start_job
                        {
                          parent_session_id;
                          child_session_id = child.id;
                          agent = agent.name;
                          description = input.description;
                        };
                      let output = background_result ~wait ~join child.id in
                      Ok
                        {
                          output;
                          content = output.output;
                          metadata =
                            Json.Object
                              [
                                ("sessionID", Json.String output.session_id);
                                ("status", Json.String output.status);
                              ];
                        }))

  let execute ~store ~agents ~authorize ~parent_session_id ?depth_limit
      ?wait ?join ?resolve_model ?is_running ?on_progress ?admit ?start_job
      ?switch ?create_child input =
    execute_typed ~store ~agents ~authorize ~parent_session_id ?depth_limit
      ?wait ?join ?resolve_model ?is_running ?on_progress ?admit ?start_job
      ?switch ?create_child input
    |> Result.map_error (fun failure -> failure.message)
end

(* ---------- question ---------- *)

module Question = struct
  let name = "question"

  let id = "opencode.tool.question"

  let codemode = false

  let description =
    {|Use this tool when you genuinely need a decision or clarification from the user, whether before starting, while working, or at the end of a turn. This allows you to:
1. Gather user preferences or requirements
2. Clarify ambiguous instructions
3. Get decisions on implementation or plan choices
4. Offer choices to the user about what direction or next step to take.

Usage notes:
- Only ask when the answer cannot be resolved from the codebase or context
- A "Type your own answer" option is added automatically; don't include a separate option for free form answers
- Set `multiple: true` to allow selecting more than one option
- If you recommend a specific option, make that the first option in the list and add "(Recommended)" at the end of the label|}

  type option_ = { label : string; description : string }

  type prompt = {
    question : string;
    header : string;
    options : option_ list;
    multiple : bool option;
  }

  type input = { questions : prompt list }

  type output = { answers : string list list }

  type result = { output : output; content : string; metadata : Json.t }

  (* QuestionTool.CancelledError: a dismissal without a message is
     a defect, never model-facing tool output; it resurfaces as a
     typed failure at the execution boundary. *)
  exception Cancelled

  let cancelled_message = "The user dismissed this question"

  let permission_request =
    { action = "question"; resources = [ "*" ]; save = None }

  let to_model_content questions answers =
    let formatted =
      List.mapi
        (fun index (question : prompt) ->
          let answer =
            match List.nth_opt answers index with
            | Some (_ :: _ as values) -> String.concat ", " values
            | _ -> "Unanswered"
          in
          Printf.sprintf "\"%s\"=\"%s\"" question.question answer)
        questions
      |> String.concat ", "
    in
    "User has answered your questions: " ^ formatted
    ^ ". You can now continue with the user's answers in mind."

  (* Form field for one question (question.ts toField). *)
  type field = {
    key : string;
    title : string;
    description : string;
    type_ : string;
    options : (string * string * string) list;
        (* value, label, description *)
    custom : bool;
  }

  let to_field (question : prompt) index =
    {
      key = "q" ^ string_of_int index;
      title = question.header;
      description = question.question;
      type_ =
        (if question.multiple = Some true then "multiselect" else "string");
      options =
        List.map
          (fun (option : option_) ->
            (option.label, option.label, option.description))
          question.options;
      custom = true;
    }

  type form_request = {
    session_id : string;
    title : string;
    metadata : Json.t;
    fields : field list;
  }

  type answer_value = Single of string | Multiple of string list

  type form_state =
    | Answered of (string * answer_value) list
    | Cancelled of string option

  let form_request ~session_id ?message_id ?parent_id ~call_id input =
    {
      session_id;
      title = "Questions";
      metadata =
        Json.Object
          [
            ("kind", Json.String "question");
            ( "tool",
              Json.Object
                (List.filter_map
                   (fun field -> field)
                   [
                     Option.map
                       (fun message_id ->
                         ("messageID", Json.String message_id))
                       message_id;
                     Some
                       ( "id",
                         Json.String
                           (Option.value parent_id ~default:call_id) );
                   ]) );
          ];
      fields = List.mapi (fun index q -> to_field q index) input.questions;
    }

  let execute ~authorize ~ask ~session_id ?message_id ?parent_id ~call_id
      input =
    if not (authorize permission_request) then
      Error "Permission denied: question"
    else
      match
        ask (form_request ~session_id ?message_id ?parent_id ~call_id input)
      with
      | Cancelled (Some message) -> Error message
      | Cancelled None -> raise Cancelled
      | Answered answers ->
          let output =
            {
              answers =
                List.mapi
                  (fun index _ ->
                    match List.assoc_opt ("q" ^ string_of_int index) answers with
                    | None -> []
                    | Some (Multiple values) -> values
                    | Some (Single value) -> [ value ])
                  input.questions;
            }
          in
          Ok
            {
              output;
              content = to_model_content input.questions output.answers;
              metadata =
                Json.Object
                  [
                    ( "answers",
                      Json.Array
                        (List.map
                           (fun values ->
                             Json.Array
                               (List.map (fun v -> Json.String v) values))
                           output.answers) );
                  ];
            }

  (* Input schema decode with Effect issue paths/messages:
     questions[0].options[1].label and friends, all collected. *)
  let validate json =
    match json with
    | Json.Object fields ->
        let issues = ref [] in
        let validate_option path json =
          match json with
          | Json.Object fields ->
              let label =
                validate_string issues fields (path ^ ".label") "label"
              in
              let description =
                validate_string issues fields (path ^ ".description")
                  "description"
              in
              (match (label, description) with
              | Some label, Some description -> Some { label; description }
              | _ -> None)
          | _ ->
              issues := !issues @ [ (path, "Expected an object") ];
              None
        in
        let validate_prompt index json =
          let path = Printf.sprintf "questions[%d]" index in
          match json with
          | Json.Object fields ->
              let question =
                validate_string issues fields (path ^ ".question") "question"
              in
              let header =
                validate_string issues fields (path ^ ".header") "header"
              in
              let options =
                match List.assoc_opt "options" fields with
                | None ->
                    issues :=
                      !issues @ [ (path ^ ".options", "Missing key") ];
                    None
                | Some (Json.Array items) ->
                    Some
                      (List.filter_map
                         (fun (index, item) ->
                           validate_option
                             (Printf.sprintf "%s.options[%d]" path index)
                             item)
                         (List.mapi (fun index item -> (index, item)) items))
                | Some _ ->
                    issues :=
                      !issues @ [ (path ^ ".options", "Expected an array") ];
                    None
              in
              let multiple =
                match List.assoc_opt "multiple" fields with
                | None -> None
                | Some (Json.Bool value) -> Some value
                | Some _ ->
                    issues :=
                      !issues
                      @ [ (path ^ ".multiple", "Expected boolean") ];
                    None
              in
              (match (question, header, options) with
              | Some question, Some header, Some options ->
                  Some { question; header; options; multiple }
              | _ -> None)
          | _ ->
              issues := !issues @ [ (path, "Expected an object") ];
              None
        in
        let questions =
          match List.assoc_opt "questions" fields with
          | None ->
              issues := !issues @ [ ("questions", "Missing key") ];
              None
          | Some (Json.Array []) ->
              issues :=
                !issues
                @ [
                    ( "questions",
                      "Expected a value with a length of at least 1" );
                  ];
              None
          | Some (Json.Array items) ->
              Some
                (List.filter_map
                   (fun (index, item) -> validate_prompt index item)
                   (List.mapi (fun index item -> (index, item)) items))
          | Some _ ->
              issues := !issues @ [ ("questions", "Expected an array") ];
              None
        in
        (match (!issues, questions) with
        | [], Some questions -> Ok { questions }
        | _ -> Error !issues)
    | _ -> Error [ ("root", "Expected an object") ]

  let input_of_json json =
    match validate json with
    | Ok input -> Ok input
    | Error ((path, message) :: _) -> Error (path ^ ": " ^ message)
    | Error [] -> Error "invalid input"
end

(* ---------- todowrite ---------- *)

module Todo = struct
  let name = "todowrite"

  let id = "opencode.tool.todo"

  let codemode = false

  (* tool/todowrite.txt, verbatim. *)
  let description =
    {|Create and update a todo list for the current session. The user sees it as your working plan.

Use it proactively when a task has 3 or more distinct steps, or when the user gives several tasks or asks for a todo list. Skip it for a single simple task or a purely conversational request. When in doubt, use it.

- Send the full list on every call; it replaces the previous one.
- Mark items `in_progress` when you start them and `completed` as soon as they're actually done.
- Only call it when the list changes.
|}

  type status = Pending | In_progress | Completed | Cancelled

  let status_to_string = function
    | Pending -> "pending"
    | In_progress -> "in_progress"
    | Completed -> "completed"
    | Cancelled -> "cancelled"

  let status_of_string = function
    | "pending" -> Some Pending
    | "in_progress" -> Some In_progress
    | "completed" -> Some Completed
    | "cancelled" -> Some Cancelled
    | _ -> None

  type info = { content : string; status : status }

  type input = { todos : info list }

  type output = { todos : info list }

  type result = { output : output; content : string; metadata : Json.t }

  (* The tool registers only under the opt-in [todo] flag. *)
  let available ~enabled = enabled

  let permission_request =
    { action = name; resources = [ "*" ]; save = Some [ "*" ] }

  let summarize (todos : info list) =
    match todos with
    | [] -> "Todos cleared"
    | _ ->
        let count status =
          List.length (List.filter (fun (todo : info) -> todo.status = status) todos)
        in
        let counts =
          Printf.sprintf "%d/%d completed" (count Completed)
            (List.length todos)
          :: List.filter_map
               (fun status ->
                 let n = count status in
                 if n = 0 then None
                 else
                   Some
                     (Printf.sprintf "%d %s" n
                        (String.map
                           (fun c -> if c = '_' then ' ' else c)
                           (status_to_string status))))
               [ In_progress; Pending; Cancelled ]
          |> String.concat ", "
        in
        let active =
          List.filter (fun (todo : info) -> todo.status = In_progress) todos
          |> List.map (fun (todo : info) -> Json.to_string (Json.String todo.content))
        in
        "Todos updated: " ^ counts
        ^
        if active = [] then ""
        else ". In progress: " ^ String.concat ", " active

  let info_to_json (todo : info) =
    Json.Object
      [
        ("content", Json.String todo.content);
        ("status", Json.String (status_to_string todo.status));
      ]

  let todos_to_json (todos : info list) = Json.Array (List.map info_to_json todos)

  (* Session todo state: each call replaces the full list. The
     original projects it from the tool output/metadata. *)
  type state = { mutable current : info list }

  let create_state () = { current = [] }

  let execute ~authorize ?state input =
    if not (authorize permission_request) then
      Error "Unable to update todos"
    else begin
      (match state with Some state -> state.current <- input.todos | None -> ());
      let output = { todos = input.todos } in
      Ok
        {
          output;
          content = summarize input.todos;
          metadata = Json.Object [ ("todos", todos_to_json input.todos) ];
        }
    end

  (* Input schema decode with Effect issue paths/messages. *)
  let validate json =
    match json with
    | Json.Object fields ->
        let issues = ref [] in
        let validate_info index json =
          let path = Printf.sprintf "todos[%d]" index in
          match json with
          | Json.Object fields ->
              let content =
                validate_string issues fields (path ^ ".content") "content"
              in
              let status =
                match List.assoc_opt "status" fields with
                | None ->
                    issues :=
                      !issues @ [ (path ^ ".status", "Missing key") ];
                    None
                | Some (Json.String text) -> (
                    match status_of_string text with
                    | Some status -> Some status
                    | None ->
                        issues :=
                          !issues
                          @ [
                              ( path ^ ".status",
                                "Expected \"pending\" | \"in_progress\" | \
                                 \"completed\" | \"cancelled\"" );
                            ];
                        None)
                | Some _ ->
                    issues :=
                      !issues
                      @ [
                          ( path ^ ".status",
                            "Expected \"pending\" | \"in_progress\" | \
                             \"completed\" | \"cancelled\"" );
                        ];
                    None
              in
              (match (content, status) with
              | Some content, Some status -> Some { content; status }
              | _ -> None)
          | _ ->
              issues := !issues @ [ (path, "Expected an object") ];
              None
        in
        let todos =
          match List.assoc_opt "todos" fields with
          | None ->
              issues := !issues @ [ ("todos", "Missing key") ];
              None
          | Some (Json.Array items) ->
              Some
                (List.filter_map
                   (fun (index, item) -> validate_info index item)
                   (List.mapi (fun index item -> (index, item)) items))
          | Some _ ->
              issues := !issues @ [ ("todos", "Expected an array") ];
              None
        in
        (match (!issues, todos) with
        | [], Some todos -> Ok { todos }
        | _ -> Error !issues)
    | _ -> Error [ ("root", "Expected an object") ]

  let input_of_json json =
    match validate json with
    | Ok input -> Ok input
    | Error ((path, message) :: _) -> Error (path ^ ": " ^ message)
    | Error [] -> Error "invalid input"
end
