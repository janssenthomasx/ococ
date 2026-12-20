(* Verbatim extract of lib/permission.ml: effect/rule/ruleset (9-20), wildcard + evaluate surface (172-482), path_actions/explore_permissions/expand_home/expand_permissions (291, 560-574, 588-658). *)
type effect = Allow | Deny | Ask

let effect_to_string = function Allow -> "allow" | Deny -> "deny" | Ask -> "ask"

let effect_of_string = function
  | "allow" -> Some Allow
  | "deny" -> Some Deny
  | "ask" -> Some Ask
  | _ -> None

type rule = { action : string; resource : string; effect : effect }
type ruleset = rule list

let normalize_slashes s = String.map (fun c -> if c = '\\' then '/' else c) s

(* Tokens after the original's regex compilation: '*' -> any run,
   '?' -> any single char, everything else literal. A trailing " *"
   becomes an optional group: "foo *" matches "foo" and "foo ...".
   The original compiles to a JS RegExp without the u flag, so '.'
   is one UTF-16 code unit: a BMP character is one unit, an astral
   character two. Decode UTF-8 into code units to match. Matching
   is the classic two-row DP, O(tokens * units), no backtracking
   blowup on patterns like "*a*a*a*b". *)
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

(* JS RegExp i flag: Unicode simple case folding. Cover ASCII,
   Latin-1, Greek and Cyrillic capitals; other units fold to
   themselves. *)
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
    (* escaped.endsWith(" .*") -> "( .*)?" *)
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

(* policy.ts: path actions ignore case by default on darwin and
   win32; only Windows-shaped path resources ignore case on Linux,
   plus an explicit case_insensitive option. *)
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

(* Session permissions are stored as the wire JSON rule list
   [{action,resource,effect}]; malformed entries drop. *)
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

(* permission.ts configured policy: agent rules ++ session rules,
   last match wins. *)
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

(* Verbatim extract of lib/permission.ml: path_actions (291), explore_permissions (560-574), expand_home + expand_permissions (588-658). *)
let path_actions = [ "external_directory"; "read"; "edit" ]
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
(* Config rules expand ~/ and $HOME/ only for path actions
   (config/plugin/agent.ts expandPermissions). *)
let expand_home ~home resource =
  (* path.posix.join for POSIX homes, path.win32.join otherwise:
     join normalizes ".", "..", duplicate and trailing separators. *)
  let windows = not (String.length home > 0 && home.[0] = '/') in
  let sep = if windows then '\\' else '/' in
  let join relative =
    let relative =
      if windows then
        String.map (fun c -> if c = '/' then '\\' else c) relative
      else relative
    in
    let home =
      if windows then
        String.map (fun c -> if c = '/' then '\\' else c) home
      else home
    in
    let absolute = String.length home > 0 && home.[0] = sep in
    let drive =
      if
        windows && String.length home >= 2 && home.[1] = ':'
      then String.sub home 0 2
      else ""
    in
    let segments text =
      String.split_on_char sep text
      |> List.filter (fun part -> part <> "" && part <> ".")
    in
    let home_segments =
      segments
        (if drive = "" then home
         else String.sub home 2 (String.length home - 2))
    in
    let stack =
      List.fold_left
        (fun stack part ->
          if part = ".." then
            match stack with
            | [] -> if absolute || drive <> "" then [] else [ ".." ]
            | ".." :: _ -> ".." :: stack
            | _ :: rest -> rest
          else part :: stack)
        (List.rev home_segments) (segments relative)
    in
    let body = String.concat (String.make 1 sep) (List.rev stack) in
    if drive <> "" then
      if absolute || (String.length home > 2 && home.[2] = sep) then
        drive ^ String.make 1 sep ^ body
      else if body = "" then drive ^ "."
      else drive ^ body
    else if absolute then String.make 1 sep ^ body
    else if body = "" then "."
    else body
  in
  if resource = "~" || resource = "$HOME" then home
  else if String.length resource >= 2 && String.sub resource 0 2 = "~/"
  then join (String.sub resource 2 (String.length resource - 2))
  else if
    String.length resource >= 6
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
