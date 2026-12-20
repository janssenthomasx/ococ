(* Oracle stub for Permission: rule engine, managed policy and the
   pending registry copied from lib/permission.ml. The registry is
   list-based in registration (seq) order instead of a Hashtbl, so
   cascade event order is deterministic and matches the SLA model. *)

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
  metadata : (string * string) list;
  metadata_json : (string * Message.json) list option;
  tool_name : string option;
  tool_input : Message.json option;
  scope : string option;
  files : Message.json option;
}

let make_request ?id ?save ?source ?message ?scope ?(required = false)
    ?(metadata = []) ?metadata_json ?tool_name ?tool_input ?files ~session_id
    ~action ~resources () =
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
    metadata_json;
    tool_name;
    tool_input;
    scope;
    files;
  }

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

let metadata_json_fields metadata =
  List.map (fun (key, value) -> (key, json_of_message value)) metadata

let metadata_json_of_request request =
  (match request.metadata_json with
   | Some entries -> metadata_json_fields entries
   | None ->
       List.map
         (fun (key, value) ->
           ( key,
             if
               request.action = "webfetch" && key = "timeout"
               && float_of_string_opt value <> None
             then Json.Number value
             else Json.String value ))
         request.metadata)
  @ (match request.files with
    | Some files -> [ ("files", json_of_message files) ]
    | None -> [])

let metadata_json (request : request) =
  match metadata_json_of_request request with
  | [] -> None
  | fields -> Some (Json.Object fields)

(* ---------- Wildcard.match ---------- *)

let normalize_slashes s = String.map (fun c -> if c = '\\' then '/' else c) s

type token = Lit of int | Star | Quest

let code_units s =
  let len = String.length s in
  let units = ref [] in
  let push cp =
    if cp < 0x10000 then units := cp :: !units
    else begin
      let v = cp - 0x10000 in
      units := (0xDC00 + (v land 0x3FF)) :: (0xD800 + (v lsr 10)) :: !units
    end
  in
  let cont i =
    if i < len then
      let c = Char.code s.[i] in
      if c >= 0x80 && c < 0xC0 then Some (c land 0x3F) else None
    else None
  in
  let rec go i =
    if i < len then begin
      let c = Char.code s.[i] in
      if c < 0x80 then begin push c; go (i + 1) end
      else if c >= 0xC2 && c < 0xE0 then
        match cont (i + 1) with
        | Some a -> push (((c land 0x1F) lsl 6) lor a); go (i + 2)
        | None -> push (0x110000 + c); go (i + 1)
      else if c >= 0xE0 && c < 0xF0 then
        match (cont (i + 1), cont (i + 2)) with
        | Some a, Some b ->
            push (((c land 0x0F) lsl 12) lor (a lsl 6) lor b); go (i + 3)
        | _ -> push (0x110000 + c); go (i + 1)
      else if c >= 0xF0 && c < 0xF5 then
        match (cont (i + 1), cont (i + 2), cont (i + 3)) with
        | Some a, Some b, Some d ->
            push
              (((c land 0x07) lsl 18) lor (a lsl 12) lor (b lsl 6) lor d);
            go (i + 4)
        | _ -> push (0x110000 + c); go (i + 1)
      else begin push (0x110000 + c); go (i + 1) end
    end
  in
  go 0;
  Array.of_list (List.rev !units)

let fold_unit u =
  if u >= 0x41 && u <= 0x5A then u + 0x20
  else if u >= 0xC0 && u <= 0xDE && u <> 0xD7 then u + 0x20
  else if u >= 0x391 && u <= 0x3A1 then u + 0x20
  else if u >= 0x3A3 && u <= 0x3AB then u + 0x20
  else if u >= 0x410 && u <= 0x42F then u + 0x20
  else if u = 0x212A then Char.code 'k'
  else if u = 0x178 then 0xFF
  else if u = 0x17F then Char.code 's'
  else u

let tokens_of_pattern pattern =
  Array.map
    (fun u ->
      if u = Char.code '*' then Star
      else if u = Char.code '?' then Quest
      else Lit u)
    (code_units pattern)

let match_tokens ~ignore_case tokens input =
  let n = Array.length input in
  let prev = Array.make (n + 1) false in
  prev.(0) <- true;
  Array.iter
    (fun token ->
      let cur = Array.make (n + 1) false in
      (match token with
       | Star ->
           cur.(0) <- prev.(0);
           for j = 1 to n do
             cur.(j) <- prev.(j) || cur.(j - 1)
           done
       | Quest ->
           for j = 1 to n do
             cur.(j) <- prev.(j - 1)
           done
       | Lit c ->
           let c = if ignore_case then fold_unit c else c in
           for j = 1 to n do
             let d = input.(j - 1) in
             let d = if ignore_case then fold_unit d else d in
             cur.(j) <- prev.(j - 1) && c = d
           done);
      Array.blit cur 0 prev 0 (n + 1))
    tokens;
  prev.(n)

let wildcard_match ?(ignore_case = false) input pattern =
  let input = code_units (normalize_slashes input) in
  let pattern = normalize_slashes pattern in
  let len = String.length pattern in
  if len >= 2 && pattern.[len - 2] = ' ' && pattern.[len - 1] = '*' then
    let prefix = String.sub pattern 0 (len - 2) in
    match_tokens ~ignore_case (tokens_of_pattern prefix) input
    || match_tokens ~ignore_case
         (Array.append (tokens_of_pattern prefix) [| Lit (Char.code ' '); Star |])
         input
  else match_tokens ~ignore_case (tokens_of_pattern pattern) input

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
  && String.for_all
       (fun c ->
         (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
         || (c >= '0' && c <= '9') || c = '_' || c = '-')
       (String.sub s 4 (String.length s - 4))

type evaluate_options = {
  case_insensitive : bool option;
  machine_case_insensitive : (string -> bool option) option;
}

let default_options =
  { case_insensitive = None; machine_case_insensitive = None }

let is_machine_name s =
  let len = String.length s in
  len >= 2 && len <= 63 && s <> "local" && s.[0] >= 'a' && s.[0] <= 'z'
  && String.for_all
       (fun c ->
         (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '-')
       s

let is_machine_rest s =
  s = "*"
  || (String.length s >= 1 && s.[0] = '~')
  || (String.length s >= 1 && s.[0] = '\\')
  || (String.length s >= 1 && s.[0] = '/'
      && (String.length s = 1 || s.[1] <> '/'))
  || (String.length s >= 3
      && ((s.[0] >= 'A' && s.[0] <= 'Z') || (s.[0] >= 'a' && s.[0] <= 'z'))
      && s.[1] = ':' && (s.[2] = '/' || s.[2] = '\\'))

let platform_ignores_case =
  lazy
    (Sys.os_type = "Win32" || Sys.os_type = "Cygwin"
     || Sys.file_exists "/System/Library/CoreServices")

let ignores_case ?(options = default_options) action resource =
  if not (List.mem action path_actions) then
    Sys.os_type = "Win32" || Sys.os_type = "Cygwin"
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
                    ~default:(Lazy.force platform_ignores_case)
            else
              Option.value options.case_insensitive
                ~default:(Lazy.force platform_ignores_case)
        | _ ->
            Option.value options.case_insensitive
              ~default:(Lazy.force platform_ignores_case))
    | None ->
        Option.value options.case_insensitive ~default:(Lazy.force platform_ignores_case)

type policy =
  | Rules of ruleset
  | Override of policy * ruleset
  | Fallback of policy * policy

let empty = Rules []
let from_rules rulesets = Rules (List.concat rulesets)

let rules_of_json = function
  | Some (Json.Array items) ->
      List.filter_map
        (fun item ->
          match
            ( Json.find "action" item,
              Json.find "resource" item,
              Json.find "effect" item )
          with
          | Some (Json.String action), Some (Json.String resource),
            Some (Json.String effect) -> (
              match effect_of_string effect with
              | Some effect -> Some { action; resource; effect }
              | None -> None)
          | _ -> None)
        items
  | _ -> []

let policy_for agent_rules session_permissions =
  from_rules [ agent_rules; rules_of_json session_permissions ]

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
  else
    wildcard_match
      ~ignore_case:(Sys.os_type = "Win32" || Sys.os_type = "Cygwin")
      action rule.action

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

let saved_policy saved =
  from_rules
    [
      List.map
        (fun (action, resource) -> { action; resource; effect = Allow })
        saved;
    ]

(* ---------- managed policy ---------- *)

type managed_statement = {
  m_action : string;
  m_resource : string;
  m_effect : string;
  m_message : string;
}

let managed_match ?options ?tool_action ?tool_resource statements action
    resource =
  List.find_opt
    (fun statement ->
      statement.m_action = action
      && wildcard_match
           ~ignore_case:
             (ignores_case ?options
                (Option.value tool_action ~default:action)
                tool_resource)
           resource statement.m_resource)
    statements

let managed_decision statements action resource =
  match managed_match statements action resource with
  | Some statement -> statement.m_effect
  | None -> "allow"

type managed_tool_decision = Managed_deny of string | Managed_ask

let opaque_shell_denied statements action =
  let relevant =
    List.find_opt
      (fun statement ->
        statement.m_action = action
        &&
        if statement.m_effect = "allow" then
          statement.m_resource = "*" || statement.m_resource = "shell:*"
        else
          statement.m_resource = "*"
          || (String.length statement.m_resource >= 6
             && String.sub statement.m_resource 0 6 = "shell:"))
      statements
  in
  match relevant with
  | Some statement -> statement.m_effect = "deny"
  | None -> false

let managed_tool_policy ?options statements (request : request) =
  let denied =
    List.find_map
      (fun resource ->
        match
          managed_match ?options ~tool_action:request.action
            ~tool_resource:resource statements "tool.use"
            (request.action ^ ":" ^ resource)
        with
        | Some statement when statement.m_effect = "deny" ->
            Some statement.m_message
        | _ -> None)
      request.resources
  in
  match denied with
  | Some message -> Some (Managed_deny message)
  | None ->
    let auto_denied =
      List.exists
        (fun resource ->
          match
            managed_match ?options ~tool_action:request.action
              ~tool_resource:resource statements "experimental.tool.auto"
              (request.action ^ ":" ^ resource)
          with
          | Some statement -> statement.m_effect = "deny"
          | None -> false)
        request.resources
    in
    if auto_denied then Some Managed_ask
    else if
      request.action = "shell"
      && List.mem_assoc "reason" request.metadata
      && (opaque_shell_denied statements "tool.use"
         || opaque_shell_denied statements "experimental.tool.auto")
    then Some Managed_ask
    else None

let managed_save_denied ?options statements (request : request) =
  List.exists
    (fun resource ->
      match
        managed_match ?options ~tool_action:request.action
          ~tool_resource:resource statements "experimental.permission.save"
          (request.action ^ ":" ^ resource)
      with
      | Some statement -> statement.m_effect = "deny"
      | None -> false)
    (request.resources @ Option.value request.save ~default:[])

(* ---------- assert decision ---------- *)

type blocked = {
  rules : ruleset;
  permission : string;
  resources : string list;
  reason : string option;
}

type decision =
  | Allowed
  | Denied of blocked
  | Asking of request

let decide ?options ?unattended ?(managed = []) ~policy ~saved
    (request : request) =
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
    match managed_tool_policy ?options managed request with
    | Some (Managed_deny message) ->
        Denied
          {
            rules = relevant policy request.action;
            permission = request.action;
            resources = request.resources;
            reason = Some message;
          }
    | Some Managed_ask -> (
        match unattended with
        | None -> Asking { request with required = true; save = None }
        | Some _ ->
            Denied
              {
                rules = relevant policy request.action;
                permission = request.action;
                resources = request.resources;
                reason =
                  Some
                    (Printf.sprintf
                       "Permission %s needs approval, and nobody is present \
                        to give it"
                       request.action);
              })
    | None ->
    let save_denied = managed_save_denied ?options managed request in
    let request = if save_denied then { request with save = None } else request in
    let effective =
      if save_denied then policy else fallback policy (saved_policy saved)
    in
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

let cascade_reaches (answered : request) (other : request) =
  match (answered.scope, other.scope) with
  | Some a, Some b -> a <> "" && a = b
  | _ -> other.session_id = answered.session_id

(* ---------- pending registry (seq-ordered) ---------- *)

type waiter = {
  request : request;
  seq : int;
  mutable answer : (reply * string option) option;
}

let waiter_seq = ref 0
let waiters : waiter list ref = ref []

type event =
  | Asked of request
  | Replied of { session_id : string; request_id : string; reply : reply }

let event_hook : (event -> unit) ref = ref (fun _ -> ())
let set_event_hook hook = event_hook := hook
let emit_event event = try !event_hook event with _ -> ()

let pending_requests () =
  !waiters
  |> List.filter (fun waiter -> waiter.answer = None)
  |> List.sort (fun a b -> compare a.seq b.seq)
  |> List.map (fun waiter -> waiter.request)

let find_pending request_id =
  match
    List.find_opt (fun waiter -> waiter.request.id = request_id) !waiters
  with
  | Some waiter when waiter.answer = None -> Some waiter.request
  | _ -> None

let register_pending request =
  let exists =
    List.exists (fun waiter -> waiter.request.id = request.id) !waiters
  in
  if not exists then begin
    incr waiter_seq;
    waiters :=
      !waiters @ [ { request; seq = !waiter_seq; answer = None } ]
  end;
  if not exists then emit_event (Asked request);
  not exists

let remove_pending request_id =
  waiters :=
    List.filter (fun waiter -> waiter.request.id <> request_id) !waiters

let for_session session_id =
  List.filter
    (fun request -> request.session_id = session_id)
    (pending_requests ())

let reject_session session_id =
  Host_log.log ("reject_session " ^ session_id);
  List.iter
    (fun waiter ->
      if waiter.request.session_id = session_id && waiter.answer = None then
        waiter.answer <- Some (Reject, None))
    !waiters;
  waiters :=
    List.filter
      (fun waiter -> waiter.request.session_id <> session_id)
      !waiters

let resolve_pending ~request_id ~reply ?message () =
  match
    List.find_opt (fun waiter -> waiter.request.id = request_id) !waiters
  with
  | None -> false
  | Some waiter when waiter.answer <> None -> false
  | Some waiter ->
      let answered = ref [ waiter ] in
      waiter.answer <- Some (reply, message);
      (if reply = Always && not waiter.request.required then
         match waiter.request.save with
         | Some (_ :: _ as save) ->
             List.iter
               (fun other ->
                 if
                   other.request.id <> waiter.request.id
                   && other.answer = None && not other.request.required
                   && cascade_reaches waiter.request other.request
                   && other.request.action = waiter.request.action
                   && List.for_all
                        (fun resource ->
                          List.exists
                            (fun pattern ->
                              wildcard_match
                                ~ignore_case:
                                  (ignores_case other.request.action
                                     (Some resource))
                                resource pattern)
                            save)
                        other.request.resources
                 then begin
                   other.answer <- Some (Always, message);
                   answered := !answered @ [ other ]
                 end)
               !waiters
         | _ -> ());
      (if reply = Reject then
         List.iter
           (fun other ->
             if
               other.request.session_id = waiter.request.session_id
               &&
               match (other.request.source, waiter.request.source) with
               | Some a, Some b -> a.message_id = b.message_id
               | None, None -> true
               | _ -> false
             then
               if other.answer = None then begin
                 other.answer <- Some (Reject, message);
                 answered := !answered @ [ other ]
               end)
           !waiters);
      List.iter
        (fun waiter ->
          match waiter.answer with
          | Some (reply, _) ->
              emit_event
                (Replied
                   {
                     session_id = waiter.request.session_id;
                     request_id = waiter.request.id;
                     reply;
                   })
          | None -> ())
        !answered;
      true

let wait_reply request =
  match
    List.find_opt (fun waiter -> waiter.request.id = request.id) !waiters
  with
  | Some waiter -> (
      match waiter.answer with
      | Some answer ->
          remove_pending request.id;
          answer
      | None -> (Reject, None))
  | None -> (Reject, None)
