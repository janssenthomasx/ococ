(* Mirror stub for lib/tool_glob.ml: scripted leaf.
   Authorizes (action glob, resources [pattern], save
   ["*"], metadata pattern) then returns scripted
   entries; pattern "ERR" fails, "none" finds nothing,
   limit 1 truncates. *)

let name = "glob"
let id = "opencode.tool.glob"
let description = "Find files by glob pattern (stub)."

type input = {
  pattern : string;
  path : string option;
  hidden : bool option;
  limit : int option;
}

type entry = { path : string; entry_type : string }

type result = { entries : entry list; truncated : bool; count : int }

type permission_request = {
  action : string;
  resources : string list;
  save : string list option;
  metadata : (string * Message.json) list;
}

let contains s needle =
  let n = String.length s and m = String.length needle in
  let rec go i = i + m <= n && (String.sub s i m = needle || go (i + 1)) in
  m = 0 || go 0

let to_model_content ~cwd entries truncated =
  let paths = List.map (fun (e : entry) -> e.path) entries in
  "GLOB cwd=" ^ cwd ^ " n=" ^ string_of_int (List.length entries)
  ^ " trunc=" ^ (if truncated then "true" else "false")
  ^ " paths=[" ^ String.concat "," paths ^ "]"

let execute ?location ?project_directory ~cwd ~authorize (input : input) =
  ignore location;
  ignore project_directory;
  ignore cwd;
  if contains input.pattern "SLOW" then Thread.delay 0.03;
  if
    not
      (authorize
         {
           action = "glob";
           resources = [ input.pattern ];
           save = Some [ "*" ];
           metadata = [ ("pattern", Message.String input.pattern) ];
         })
  then Error "Permission denied: glob"
  else if input.pattern = "ERR" then Error "glob failed"
  else if contains input.pattern "none" then
    Ok { entries = []; truncated = false; count = 0 }
  else
    let all =
      [
        { path = "src/" ^ input.pattern; entry_type = "file" };
        { path = "docs"; entry_type = "directory" };
      ]
    in
    let entries, truncated =
      match input.limit with
      | Some 1 -> ([ List.hd all ], true)
      | _ -> (all, false)
    in
    Ok { entries; truncated; count = List.length entries }
