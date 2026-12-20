(* Mirror stub for lib/tool_grep.ml: scripted leaf.
   Authorizes (action grep, resources [pattern], save
   ["*"], metadata pattern); pattern "ERR" fails,
   "many" returns two truncated matches, anything else
   one match. *)

let name = "grep"
let id = "opencode.tool.grep"
let description = "Search file contents (stub)."

type input = {
  pattern : string;
  path : string option;
  include_ : string option;
  literal : bool option;
  case_sensitive : bool option;
  limit : int option;
}

type submatch = { text : string; start : int; end_ : int }

type match_ = {
  entry_path : string;
  entry_type : string;
  line : int;
  offset : int;
  text : string;
  submatches : submatch list;
}

type result = {
  matches : match_ list;
  truncated : bool;
  count : int;
  content : string;
}

type permission_request = Tool_glob.permission_request

let contains s needle =
  let n = String.length s and m = String.length needle in
  let rec go i = i + m <= n && (String.sub s i m = needle || go (i + 1)) in
  m = 0 || go 0

let execute ?max_bytes ?location ?project_directory ~cwd ~authorize
    (input : input) =
  ignore location;
  ignore project_directory;
  ignore cwd;
  if contains input.pattern "SLOW" then Thread.delay 0.03;
  if
    not
      (authorize
         {
           Tool_glob.action = "grep";
           resources = [ input.pattern ];
           save = Some [ "*" ];
           metadata = [ ("pattern", Message.String input.pattern) ];
         })
  then Error "Permission denied: grep"
  else if input.pattern = "ERR" then Error "grep failed"
  else
    let maxb =
      match max_bytes with None -> "-" | Some n -> string_of_int n
    in
    let one line =
      {
        entry_path = "f.txt";
        entry_type = "file";
        line;
        offset = 7;
        text = "hit " ^ input.pattern;
        submatches =
          [
            {
              text = input.pattern;
              start = 0;
              end_ = String.length input.pattern;
            };
          ];
      }
    in
    if input.pattern = "many" then
      Ok
        {
          matches = [ one 3; one 9 ];
          truncated = true;
          count = 2;
          content = "GREP many maxb=" ^ maxb;
        }
    else
      Ok
        {
          matches = [ one 3 ];
          truncated = false;
          count = 1;
          content = "GREP " ^ input.pattern ^ " maxb=" ^ maxb;
        }
