(* Permission rule engine aligned with opencode:
   packages/schema/src/permission.ts (Rule/Request/Reply/Effect),
   packages/core/src/permission/policy.ts (Policy evaluate),
   packages/core/src/permission.ts (service semantics, errors),
   packages/core/src/util/wildcard.ts (Wildcard.match),
   packages/core/src/file-access.ts (external_directory),
   CLI --auto / TUI autoaccept and run noninteractive auto-reject. *)

type effect = Allow | Deny | Ask

let effect_to_string = function Allow -> "allow" | Deny -> "deny" | Ask -> "ask"

let effect_of_string = function
  | "allow" -> Some Allow
  | "deny" -> Some Deny
  | "ask" -> Some Ask
  | _ -> None

type rule = { action : string; resource : string; effect : effect }
type ruleset = rule list

type reply = Once | Always | Reject

let reply_to_string = function
  | Once -> "once"
  | Always -> "always"
  | Reject -> "reject"

(* Permission.ID: "per_" ^ ascending() *)
let create_id () = "per_" ^ Message.Identifier.ascending ()

type source = { message_id : string; id : string }

type request = {
  id : string;
  session_id : string;
  action : string;
  resources : string list;
  save : string list option;
  source : source option;
  message : string option;
  required : bool;
  (* Permission.assert metadata (artifact_publish carries title,
     provider, destination, visibility for the prompt). *)
  metadata : (string * string) list;
  (* The invoking tool call (acp/permission.ts Input.tool): ACP
     permission previews/title/locations/rawInput derive from it.
     None for asks raised outside a tool call. *)
  tool_name : string option;
  tool_input : Message.json option;
  (* Permission.assert metadata.files: the edit/write/patch diff
     preview (FileDiff.Info array) shown with the approval;
     acp/permission.ts permissionPreviews applies it to disk. *)
  files : Message.json option;
}

(* artifact_publish target + authorizer installed by the tool loop
   for one namespace-tool call (tool/plugin/artifact.ts publish). *)
type publish_target = {
  provider : string;
  destination : string;
  visibility : string;
  title : string;
}

let publish_authorizer : (publish_target -> (unit, string) result) option ref =
  ref None

let make_request ?id ?save ?source ?message ?(required = false)
    ?(metadata = []) ?tool_name ?tool_input ?files ~session_id ~action
    ~resources
    () =
  {
    id = Option.value id ~default:(create_id ());
    session_id;
    action;
    resources;
    save;
    source;
    message;
    required;
    metadata;
    tool_name;
    tool_input;
    files;
  }

(* ---------- Wildcard.match ---------- *)

let normalize_slashes s = String.map (fun c -> if c = '\\' then '/' else c) s

(* Tokens after the original's regex compilation: '*' -> any run,
   '?' -> any single char, everything else literal. A trailing " *"
   becomes an optional group: "foo *" matches "foo" and "foo ...". *)
type token = Lit of char | Star | Quest

let tokens_of_pattern pattern =
  List.init (String.length pattern) (fun i ->
      match pattern.[i] with '*' -> Star | '?' -> Quest | c -> Lit c)

let rec match_tokens ~ignore_case tokens input pos =
  match tokens with
  | [] -> pos = String.length input
  | Lit c :: rest ->
      pos < String.length input
      &&
      (let d = input.[pos] in
       if ignore_case then
         Char.lowercase_ascii c = Char.lowercase_ascii d
       else c = d)
      && match_tokens ~ignore_case rest input (pos + 1)
  | Quest :: rest ->
      pos < String.length input
      && match_tokens ~ignore_case rest input (pos + 1)
  | Star :: rest ->
      let rec try_from p =
        match_tokens ~ignore_case rest input p
        || (p < String.length input && try_from (p + 1))
      in
      try_from pos

let wildcard_match ?(ignore_case = false) input pattern =
  let input = normalize_slashes input in
  let pattern = normalize_slashes pattern in
  let len = String.length pattern in
  if len >= 2 && pattern.[len - 2] = ' ' && pattern.[len - 1] = '*' then
    (* escaped.endsWith(" .*") -> "( .*)?" *)
    let prefix = String.sub pattern 0 (len - 2) in
    match_tokens ~ignore_case (tokens_of_pattern prefix) input 0
    || match_tokens ~ignore_case
         (tokens_of_pattern prefix @ [ Lit ' '; Star ])
         input 0
  else match_tokens ~ignore_case (tokens_of_pattern pattern) input 0

(* ---------- policy.ts ---------- *)

let path_actions = [ "external_directory"; "read"; "edit" ]
let explicit_actions = [ "artifact_publish" ]

let is_universal_pattern pattern =
  let len = String.length pattern in
  let stars_end =
    let rec go i = if i < len && pattern.[i] = '*' then go (i + 1) else i in
    go 0
  in
  stars_end > 0
  && (stars_end = len
     || (stars_end + 2 = len && pattern.[stars_end] = ' '
        && pattern.[stars_end + 1] = '*'))

let is_windows_rest s =
  let len = String.length s in
  (len >= 3
  && ((s.[0] >= 'A' && s.[0] <= 'Z') || (s.[0] >= 'a' && s.[0] <= 'z'))
  && s.[1] = ':' && (s.[2] = '/' || s.[2] = '\\'))
  || (len >= 2 && s.[0] = '/' && s.[1] = '/')
  || (len >= 2 && s.[0] = '\\' && s.[1] = '\\')

let is_workspace_id s =
  String.length s > 4 && String.sub s 0 4 = "wrk_"

type evaluate_options = {
  case_insensitive : bool option;
  machine_case_insensitive : (string -> bool option) option;
}

let default_options =
  { case_insensitive = None; machine_case_insensitive = None }

(* Machine.Name: ^[a-z][a-z0-9-]{1,62}$ and not "local". *)
let is_machine_name s =
  let len = String.length s in
  len >= 2 && len <= 63 && s <> "local" && s.[0] >= 'a' && s.[0] <= 'z'
  && String.for_all
       (fun c ->
         (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '-')
       s

(* MACHINE_REST: ^(?:/(?!/)|~|[A-Za-z]:[\\/]|\\|\*$) *)
let is_machine_rest s =
  s = "*"
  || (String.length s >= 1 && s.[0] = '~')
  || (String.length s >= 1 && s.[0] = '\\')
  || (String.length s >= 1 && s.[0] = '/'
      && (String.length s = 1 || s.[1] <> '/'))
  || (String.length s >= 3
      && ((s.[0] >= 'A' && s.[0] <= 'Z') || (s.[0] >= 'a' && s.[0] <= 'z'))
      && s.[1] = ':' && (s.[2] = '/' || s.[2] = '\\'))

(* Linux host: only Windows-shaped path resources ignore case, plus an
   explicit case_insensitive option (macOS/Windows location). *)
let ignores_case ?(options = default_options) action resource =
  if not (List.mem action path_actions) then Sys.os_type = "Win32"
  else
    match resource with
    | Some resource when is_windows_rest resource -> true
    | Some resource -> (
        match String.index_opt resource ':' with
        | Some colon when colon > 1 ->
            let prefix = String.sub resource 0 colon in
            let rest =
              String.sub resource (colon + 1)
                (String.length resource - colon - 1)
            in
            if
              (prefix = "local" || is_machine_name prefix
              || is_workspace_id prefix)
              && is_windows_rest rest
            then true
            else if is_workspace_id prefix then false
            else if is_machine_name prefix && is_machine_rest rest then
              match
                Option.bind options.machine_case_insensitive (fun f ->
                    f prefix)
              with
              | Some value -> value
              | None ->
                  Option.value options.case_insensitive
                    ~default:(Sys.os_type = "Win32")
            else
              Option.value options.case_insensitive
                ~default:(Sys.os_type = "Win32")
        | _ ->
            Option.value options.case_insensitive
              ~default:(Sys.os_type = "Win32"))
    | None ->
        Option.value options.case_insensitive ~default:(Sys.os_type = "Win32")

type policy =
  | Rules of ruleset
  | Override of policy * ruleset
  | Fallback of policy * policy

let empty = Rules []
let from_rules rulesets = Rules (List.concat rulesets)

let is_empty = function Rules [] -> true | _ -> false

let override base rulesets =
  let next = List.concat rulesets in
  if next = [] then base
  else
    match base with
    | Rules rules -> Rules (rules @ next)
    | _ -> Override (base, next)

let fallback base secondary =
  if is_empty base then secondary
  else if is_empty secondary then base
  else Fallback (base, secondary)

let matches_action rule action =
  if
    rule.effect = Allow && rule.action <> action
    && List.mem action explicit_actions
  then false
  else wildcard_match action rule.action

let match_last ?(options = default_options) rules action resource =
  let ignore_case = ignores_case ~options action (Some resource) in
  List.fold_left
    (fun found rule ->
      if
        matches_action rule action
        && wildcard_match ~ignore_case resource rule.resource
      then Some rule
      else found)
    None rules

let rec evaluate_rule ?options policy action resource =
  match policy with
  | Rules rules -> match_last ?options rules action resource
  | Override (base, next) -> (
      match match_last ?options next action resource with
      | Some _ as found -> found
      | None -> evaluate_rule ?options base action resource)
  | Fallback (base, secondary) -> (
      match evaluate_rule ?options base action resource with
      | Some rule when rule.effect <> Ask -> Some rule
      | primary -> (
          match evaluate_rule ?options secondary action resource with
          | Some _ as found -> found
          | None -> primary))

let evaluate ?options policy action resource =
  match evaluate_rule ?options policy action resource with
  | Some rule -> rule
  | None -> { action; resource = "*"; effect = Ask }

(* deny > ask > allow across resources *)
let evaluate_all ?options policy action resources =
  let effects =
    List.map (fun r -> (evaluate ?options policy action r).effect) resources
  in
  if List.mem Deny effects then Deny
  else if List.mem Ask effects then Ask
  else Allow

let fold_reachable initial rules action =
  List.fold_left
    (fun reachable rule ->
      if not (matches_action rule action) then reachable
      else if is_universal_pattern rule.resource then [ rule.effect ]
      else if List.mem rule.effect reachable then reachable
      else reachable @ [ rule.effect ])
    initial rules

let rec reachable_effects policy action =
  match policy with
  | Rules rules -> fold_reachable [ Ask ] rules action
  | Override (base, next) ->
      fold_reachable (reachable_effects base action) next action
  | Fallback (base, secondary) ->
      let base_effects = reachable_effects base action in
      if not (List.mem Ask base_effects) then base_effects
      else
        let without_ask = List.filter (fun e -> e <> Ask) base_effects in
        List.fold_left
          (fun acc e -> if List.mem e acc then acc else acc @ [ e ])
          without_ask
          (reachable_effects secondary action)

let is_action_denied policy action = reachable_effects policy action = [ Deny ]

let has_deny policy action = List.mem Deny (reachable_effects policy action)

let rec relevant policy action =
  match policy with
  | Rules rules -> List.filter (fun r -> matches_action r action) rules
  | Override (base, next) ->
      relevant base action
      @ List.filter (fun r -> matches_action r action) next
  | Fallback (base, secondary) ->
      let base_rules = relevant base action in
      if not (List.mem Ask (reachable_effects base action)) then base_rules
      else relevant secondary action @ base_rules

let live_scoped initial rules action =
  List.fold_left
    (fun acc rule ->
      if not (matches_action rule action) then acc
      else if is_universal_pattern rule.resource then []
      else acc @ [ rule ])
    initial rules

let rec scoped_rules policy action =
  match policy with
  | Rules rules -> live_scoped [] rules action
  | Override (base, next) -> live_scoped (scoped_rules base action) next action
  | Fallback (base, secondary) ->
      let base_rules = scoped_rules base action in
      if not (List.mem Ask (reachable_effects base action)) then base_rules
      else scoped_rules secondary action @ base_rules

(* ---------- config / agent rules ---------- *)

(* Missing agent: everything denied (permission.ts). *)
let missing_agent_permissions = [ { action = "*"; resource = "*"; effect = Deny } ]

(* Built-in agent permissions (plugin/agent.ts), before config rules. *)
let build_permissions = [ { action = "question"; resource = "*"; effect = Allow } ]

let general_permissions =
  [ { action = "question"; resource = "*"; effect = Deny } ]

let explore_permissions =
  [
    { action = "*"; resource = "*"; effect = Deny };
    { action = "shell"; resource = "*"; effect = Allow };
    { action = "grep"; resource = "*"; effect = Allow };
    { action = "glob"; resource = "*"; effect = Allow };
    { action = "webfetch"; resource = "*"; effect = Allow };
    { action = "websearch"; resource = "*"; effect = Allow };
    { action = "read"; resource = "*"; effect = Allow };
    { action = "read"; resource = "*.env"; effect = Ask };
    { action = "read"; resource = "*.env.*"; effect = Ask };
    { action = "read"; resource = "*.env.example"; effect = Allow };
    { action = "subagent"; resource = "*"; effect = Deny };
    { action = "external_directory"; resource = "*"; effect = Allow };
  ]

(* v1 action names renamed to v2 (v1/config/migrate.ts). *)
let renamed_tool = function
  | "experimental_image_generate" -> "generate_image"
  | "experimental_video_generate" -> "generate_video"
  | action -> action

let normalize_action = function
  | "write" | "patch" | "apply_patch" -> "edit"
  | "task" -> "subagent"
  | "bash" -> "shell"
  | action -> renamed_tool action

(* Config rules expand ~/ and $HOME/ only for path actions
   (config/plugin/agent.ts expandPermissions). *)
let expand_home ~home resource =
  (* path.posix.join for POSIX homes, path.win32.join otherwise. *)
  let windows = String.contains home '\\' in
  let join relative =
    if windows then
      home ^ "\\"
      ^ String.map (fun c -> if c = '/' then '\\' else c) relative
    else home ^ "/" ^ relative
  in
  if resource = "~" || resource = "$HOME" then home
  else if String.length resource > 2 && String.sub resource 0 2 = "~/"
  then join (String.sub resource 2 (String.length resource - 2))
  else if
    String.length resource > 6
    && (String.sub resource 0 6 = "$HOME/" || String.sub resource 0 6 = "$HOME\\")
  then join (String.sub resource 6 (String.length resource - 6))
  else resource

let expand_permissions ~home rules =
  List.map
    (fun (rule : rule) ->
      if List.mem rule.action path_actions then
        { rule with resource = expand_home ~home rule.resource }
      else rule)
    rules

(* Saved "Allow always" approvals settle asks via fallback. *)
let saved_policy saved =
  from_rules
    [
      List.map
        (fun (action, resource) -> { action; resource; effect = Allow })
        saved;
    ]

(* What "Allow always" saves for a web URL: its site (permission.ts). *)
let site url =
  let lower = String.lowercase_ascii url in
  let scheme_len =
    if String.length lower > 8 && String.sub lower 0 8 = "https://"
    then Some 8
    else if String.length lower > 7 && String.sub lower 0 7 = "http://"
    then Some 7
    else None
  in
  match scheme_len with
  | None -> if String.contains url '*' || String.contains url '?' then [] else [ url ]
  | Some n ->
      let rec scan i =
        if i >= String.length url then i
        else
          match url.[i] with
          | '/' | '\\' | '?' | '#' -> i
          | '@' | '*' | ' ' | '\t' | '\n' -> -1
          | _ -> scan (i + 1)
      in
      let stop = scan n in
      if stop <= n then
        if String.contains url '*' || String.contains url '?' then []
        else [ url ]
      else
        let origin = String.sub url 0 stop in
        [ origin; origin ^ "/*" ]

(* ---------- errors (permission.ts) ---------- *)

type blocked = {
  rules : ruleset;
  permission : string;
  resources : string list;
  reason : string option;
}

let blocked_message blocked =
  Option.value blocked.reason
    ~default:("Permission denied: " ^ blocked.permission)

type error =
  | Blocked of blocked
  | Declined
  | Corrected of string
  | Not_found of string
  | Already_exists of string

let error_message = function
  | Blocked blocked -> blocked_message blocked
  | Declined -> "Permission declined"
  | Corrected feedback -> feedback
  | Not_found id -> "Permission request not found: " ^ id
  | Already_exists id -> "Permission request already pending: " ^ id

(* ---------- --auto / autoaccept ---------- *)

type mode = Prompt | Autoaccept

(* TUI: args.auto -> autoaccept, else config session.permissions.
   Required requests still prompt under autoaccept. *)
let mode_of ~auto ~config_mode = if auto then Autoaccept else config_mode

let auto_reply ~mode (request : request) =
  match mode with
  | Autoaccept when not request.required -> Some Once
  | _ -> None

(* run noninteractive: --auto approves once, otherwise auto-reject
   with feedback so the model continues without the action. *)
let permission_rejected_feedback =
  "This non-interactive run cannot ask the user for permission, so the \
   request was rejected. Continue without this action."

let noninteractive_reply ~auto (request : request) =
  if auto && not request.required then (Once, None)
  else (Reject, Some permission_rejected_feedback)

let noninteractive_requested_message (request : request) =
  Printf.sprintf "permission requested: %s (%s); auto-rejecting" request.action
    (String.concat ", " request.resources)

(* ---------- assert decision ---------- *)

type decision =
  | Allowed
  | Denied of blocked
  | Asking of request

(* evaluateInput core: configured rules first (deny wins), saved
   approvals settle asks, unattended rules settle asks for work
   nobody is present to answer, otherwise ask. *)
let decide ?options ?unattended ~policy ~saved (request : request) =
  let base_effect =
    evaluate_all ?options policy request.action request.resources
  in
  if base_effect = Deny then
    Denied
      {
        rules = relevant policy request.action;
        permission = request.action;
        resources = request.resources;
        reason = request.message;
      }
  else
    let effective = fallback policy (saved_policy saved) in
    let effect =
      evaluate_all ?options effective request.action request.resources
    in
    match effect with
    | Allow -> Allowed
    | Deny ->
        Denied
          {
            rules = relevant effective request.action;
            permission = request.action;
            resources = request.resources;
            reason = request.message;
          }
    | Ask -> (
        match unattended with
        | None -> Asking request
        | Some rules ->
            let settled = override effective [ rules ] in
            if
              evaluate_all ?options settled request.action request.resources
              = Allow
            then Allowed
            else
              Denied
                {
                  rules = relevant effective request.action;
                  permission = request.action;
                  resources = request.resources;
                  reason =
                    Some
                      (Printf.sprintf
                         "Permission %s needs approval, and nobody is \
                          present to give it"
                         request.action);
                })

(* ---------- pending store (service reply semantics) ---------- *)

type outcome = Pending | Approved | Rejected of string option

type store = {
  mutable pending : (request * outcome ref) list;
  mutable saved : (string * string) list;
  policy : policy;
}

let create_store ~policy = { pending = []; saved = []; policy }

let ask store request =
  match decide ~policy:store.policy ~saved:store.saved request with
  | Allowed -> Ok Allow
  | Denied _ -> Ok Deny
  | Asking request ->
      if List.exists (fun (r, _) -> r.id = request.id) store.pending then
        Error (Already_exists request.id)
      else begin
        store.pending <- store.pending @ [ (request, ref Pending) ];
        Ok Ask
      end

let list_pending store = List.map fst store.pending

let reply store ~request_id ~reply ?message () =
  match List.find_opt (fun (r, _) -> r.id = request_id) store.pending with
  | None -> Error (Not_found request_id)
  | Some (existing, outcome) ->
      let remove id =
        store.pending <- List.filter (fun (r, _) -> r.id <> id) store.pending
      in
      (match reply with
      | Reject ->
          outcome := Rejected message;
          remove request_id;
          (* Reject cascades to pending asks from the same message. *)
          let cascaded =
            List.filter
              (fun (r, _) ->
                r.session_id = existing.session_id
                &&
                match (r.source, existing.source) with
                | Some a, Some b -> a.message_id = b.message_id
                | None, None -> true
                | _ -> false)
              store.pending
          in
          List.iter
            (fun (r, o) ->
              o := Rejected message;
              remove r.id)
            cascaded
      | Once ->
          outcome := Approved;
          remove request_id
      | Always ->
          (match existing.save with
          | Some resources ->
              List.iter
                (fun resource ->
                  store.saved <- store.saved @ [ (existing.action, resource) ])
                resources
          | None -> ());
          outcome := Approved;
          remove request_id;
          (* Saved approvals settle other pending asks they now allow. *)
          if existing.save <> None && existing.save <> Some [] then
            List.iter
              (fun (r, o) ->
                if not r.required then
                  match
                    decide ~policy:store.policy ~saved:store.saved r
                  with
                  | Allowed ->
                      o := Approved;
                      remove r.id
                  | _ -> ())
              store.pending);
      Ok ()

(* ---------- blocking ask registry (serve surface) ----------
   A tool running on a serve worker thread registers its ask and
   blocks; the permission reply route resolves it. This is the
   same pending set the list/get/reply handlers read, so an ask
   raised by a real tool is visible and answerable over HTTP. *)

type waiter = {
  request : request;
  mutable answer : (reply * string option) option;
}

let waiters : (string, waiter) Hashtbl.t = Hashtbl.create 16
let waiters_mutex = Mutex.create ()
let waiters_cond = Condition.create ()

let pending_requests () =
  Mutex.lock waiters_mutex;
  let requests =
    Hashtbl.fold (fun _ waiter acc -> waiter.request :: acc) waiters []
  in
  Mutex.unlock waiters_mutex;
  requests

let find_pending request_id =
  Mutex.lock waiters_mutex;
  let found =
    Option.map
      (fun waiter -> waiter.request)
      (Hashtbl.find_opt waiters request_id)
  in
  Mutex.unlock waiters_mutex;
  found

let register_pending request =
  Mutex.lock waiters_mutex;
  let exists = Hashtbl.mem waiters request.id in
  if not exists then
    Hashtbl.replace waiters request.id { request; answer = None };
  Mutex.unlock waiters_mutex;
  not exists

let remove_pending request_id =
  Mutex.lock waiters_mutex;
  Hashtbl.remove waiters request_id;
  Mutex.unlock waiters_mutex

(* Permission.forSession: pending asks raised by one session. *)
let for_session session_id =
  List.filter
    (fun request -> request.session_id = session_id)
    (pending_requests ())

(* InteractionSettlement.settle on SessionEvent.Deleted: a deleted
   session's pending asks are rejected at the owner, standalone
   asks included, instead of staying unanswerable. Blocked waiters
   wake with the reject; entries leave the pending set. *)
let reject_session session_id =
  Mutex.lock waiters_mutex;
  let doomed =
    Hashtbl.fold
      (fun id waiter acc ->
        if waiter.request.session_id = session_id then id :: acc else acc)
      waiters []
  in
  List.iter
    (fun id ->
      match Hashtbl.find_opt waiters id with
      | Some waiter ->
          if waiter.answer = None then waiter.answer <- Some (Reject, None);
          Hashtbl.remove waiters id
      | None -> ())
    doomed;
  Condition.broadcast waiters_cond;
  Mutex.unlock waiters_mutex

(* Resolve a pending ask; returns false when unknown/already
   answered. Reject cascades to pending asks from the same
   session+message, matching the store reply semantics above. *)
let resolve_pending ~request_id ~reply ?message () =
  Mutex.lock waiters_mutex;
  match Hashtbl.find_opt waiters request_id with
  | None ->
      Mutex.unlock waiters_mutex;
      false
  | Some waiter ->
      waiter.answer <- Some (reply, message);
      (if reply = Reject then
         Hashtbl.iter
           (fun _ other ->
             if
               other.request.session_id = waiter.request.session_id
               &&
               match (other.request.source, waiter.request.source) with
               | Some a, Some b -> a.message_id = b.message_id
               | None, None -> true
               | _ -> false
             then
               if other.answer = None then
                 other.answer <- Some (Reject, message))
           waiters);
      Condition.broadcast waiters_cond;
      Mutex.unlock waiters_mutex;
      true

(* Block until the ask is answered through [resolve_pending]. *)
let wait_reply request =
  Mutex.lock waiters_mutex;
  let waiter =
    match Hashtbl.find_opt waiters request.id with
    | Some waiter -> waiter
    | None ->
        let waiter = { request; answer = None } in
        Hashtbl.replace waiters request.id waiter;
        waiter
  in
  while waiter.answer = None do
    Condition.wait waiters_cond waiters_mutex
  done;
  let answer = Option.get waiter.answer in
  Hashtbl.remove waiters request.id;
  Mutex.unlock waiters_mutex;
  answer
