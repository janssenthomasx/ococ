(* Mechanical extract of lib/permission.ml for the
   managed_policy differential oracle: the wildcard section
   (lines 172-393) and the managed faces (lines 758-787),
   verbatim. The rest of Permission is a later slice. *)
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

type managed_statement = {
  m_action : string;
  m_resource : string;
  m_effect : string; (* allow | deny *)
  m_message : string;
}

let policy_blocked_message organization =
  match organization with
  | Some name when name <> "" -> "Blocked by " ^ name ^ "'s policy"
  | Some _ -> "Blocked by your organization's policy"
  | None -> "Blocked by configuration policy"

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
