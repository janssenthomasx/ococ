(* Oracle stub for Instructions: the skill record, origin-version
   registry and prepare/to_model_output surface copied from
   lib/instructions.ml, scanning the real fixture filesystem. *)

let join dir name =
  if dir = "" then name
  else if dir.[String.length dir - 1] = '/' then dir ^ name
  else dir ^ "/" ^ name

let normalize path =
  let absolute =
    if String.length path > 0 && path.[0] = '/' then path
    else join (Sys.getcwd ()) path
  in
  let parts = String.split_on_char '/' absolute in
  let rec go acc = function
    | [] -> List.rev acc
    | "" :: rest | "." :: rest -> go acc rest
    | ".." :: rest -> (
        match acc with _ :: tail -> go tail rest | [] -> go [] rest)
    | part :: rest -> go (part :: acc) rest
  in
  "/" ^ String.concat "/" (go [] parts)

let resolve path =
  try Unix.realpath path with Unix.Unix_error _ -> normalize path

let is_dir path = try Sys.is_directory path with Sys_error _ -> false

let has_glob text =
  String.exists (fun c -> c = '*' || c = '?' || c = '[') text

let segment_match pattern text =
  let lp = String.length pattern and lt = String.length text in
  let rec go pi ti =
    if pi = lp then ti = lt
    else
      match pattern.[pi] with
      | '*' ->
          let rec star k = k <= lt && (go (pi + 1) k || star (k + 1)) in
          star ti
      | '?' -> ti < lt && go (pi + 1) (ti + 1)
      | c -> ti < lt && text.[ti] = c && go (pi + 1) (ti + 1)
  in
  go 0 0

let rec path_match pattern path =
  match (pattern, path) with
  | [], [] -> true
  | "**" :: rest, _ ->
      path_match rest path
      || (match path with [] -> false | _ :: tail -> path_match pattern tail)
  | segment :: rest, part :: tail ->
      segment_match segment part && path_match rest tail
  | _ -> false

let split_path path =
  String.split_on_char '/' path |> List.filter (fun part -> part <> "")

let scan_pattern base pattern =
  let segments = split_path pattern in
  let rec literal_prefix acc = function
    | segment :: rest when not (has_glob segment) ->
        literal_prefix (segment :: acc) rest
    | rest -> (List.rev acc, rest)
  in
  let prefix, rest = literal_prefix [] segments in
  let root = List.fold_left join base prefix in
  if rest = [] then
    if Sys.file_exists root && not (is_dir root) then [ root ] else []
  else
    let found = ref [] in
    let visited = Hashtbl.create 64 in
    let rec walk depth dir relative =
      if depth <= 32 then
        let key = resolve dir in
        if not (Hashtbl.mem visited key) then begin
          Hashtbl.add visited key ();
          let entries =
            try Array.to_list (Sys.readdir dir) with Sys_error _ -> []
          in
          List.iter
            (fun name ->
              let target = join dir name in
              let relative = relative @ [ name ] in
              if is_dir target then walk (depth + 1) target relative
              else if path_match rest relative then found := target :: !found)
            entries
        end
    in
    if is_dir root then walk 0 root [];
    List.sort String.compare !found

type skill = {
  id : string;
  name : string;
  description : string option;
  autoinvoke : bool option;
  path : string;
  content : string;
  files : (string * string) list;
  origin_server : string option;
}

let origin_versions : (string, string) Hashtbl.t = Hashtbl.create 16

let register_origin_version id version =
  Host_log.log ("register_origin_version " ^ id ^ " " ^ version);
  Hashtbl.replace origin_versions id version

let origin_version_of id = Hashtbl.find_opt origin_versions id

let instructions_text skill =
  match skill.origin_server with
  | Some server ->
      "This skill comes from MCP server \"" ^ server
      ^ "\", not from this machine.\n\n" ^ skill.content
  | None -> skill.content

let uri ?file id =
  match file with None -> "skill://" ^ id | Some file -> "skill://" ^ id ^ "/" ^ file

let is_uri value =
  String.length value >= 8 && String.sub value 0 8 = "skill://"

let ignored_directories = [ "node_modules"; ".git"; ".venv"; "venv"; "__pycache__" ]

let skill_directory skill =
  if is_uri skill.path then uri skill.id else Filename.dirname skill.path

let to_model_output skill files =
  let directory = skill_directory skill in
  String.concat "\n"
    ([
       "<skill_content name=\"" ^ skill.name ^ "\">";
       "# Skill: " ^ skill.name;
       "";
       String.trim (instructions_text skill);
       "";
       "Base directory for this skill: " ^ directory;
       "Relative paths in this skill (e.g., scripts/, reference/) are relative to this base directory.";
       "Note: file list is sampled.";
       "";
       "<skill_files>";
     ]
    @ List.map (fun file -> "<file>" ^ file ^ "</file>") files
    @ [ "</skill_files>"; "</skill_content>" ])

let prepare skill =
  let directory = skill_directory skill in
  let files =
    if skill.files <> [] then
      skill.files |> List.map fst |> List.sort String.compare
      |> (fun list ->
           let rec take count = function
             | [] -> []
             | _ :: _ when count = 0 -> []
             | item :: rest -> item :: take (count - 1) rest
           in
           take 10 list)
      |> List.map (fun file -> directory ^ "/" ^ file)
    else if Filename.basename skill.path = "SKILL.md" && not (is_uri skill.path) then
      scan_pattern directory "**/*"
      |> List.filter (fun file ->
             Filename.basename file <> "SKILL.md"
             && not
                  (List.exists
                     (fun part -> List.mem part ignored_directories)
                     (split_path
                        (String.sub file (String.length directory)
                           (String.length file - String.length directory)))))
      |> List.sort String.compare
      |> (fun list ->
           let rec take count = function
             | [] -> []
             | _ :: _ when count = 0 -> []
             | item :: rest -> item :: take (count - 1) rest
           in
           take 10 list)
    else []
  in
  (directory, to_model_output skill files)
