(* Instructions and skills discovery, mirroring opencode:
   packages/core/src/instruction-discovery.ts,
   packages/core/src/config/plugin/instruction.ts,
   packages/core/src/session/instructions.ts,
   packages/core/src/skill.ts, skill/discovery.ts, skill/instructions.ts,
   packages/core/src/config/plugin/{skill,skill-file,skill-scan}.ts,
   packages/core/src/tool/plugin/skill.ts, packages/schema/src/skill.ts.
   Watchers, remote fetching and plugin transform registration are left to
   the caller; remote instruction/skill sources take injected fetchers. *)

let join = Global_paths.join
let normalize = Config_discovery.normalize
let resolve = Config_discovery.resolve

let read_bytes path =
  let channel = open_in_bin path in
  let length = in_channel_length channel in
  let text = really_input_string channel length in
  close_in channel;
  text

let is_dir path = try Sys.is_directory path with Sys_error _ -> false

let contains_directory parent child =
  let parent = normalize parent and child = normalize child in
  child = parent
  || String.length child > String.length parent
     && String.sub child 0 (String.length parent + 1) = parent ^ "/"

(* --- instruction files --- *)

type file = { path : string; content : string }

(* Guidance belongs in context; a file this large is not guidance. *)
let max_bytes = 512 * 1024

type read_outcome = Found of file | Missing | Unavailable

let read_file ?(display_path = None) path =
  let display = Option.value display_path ~default:path in
  try
    let info = Unix.stat path in
    if info.Unix.st_kind <> Unix.S_REG then Missing
    else if info.Unix.st_size > max_bytes then Missing
    else
      let content = read_bytes path in
      if String.length content > max_bytes then Missing
      else Found { path = display; content }
  with
  | Unix.Unix_error
      ((Unix.ENOENT | Unix.ENOTDIR | Unix.EISDIR | Unix.EACCES | Unix.EPERM), _, _)
  | Sys_error _ ->
      Missing
  | Unix.Unix_error _ -> Unavailable

(* CLAUDE.md stands in for AGENTS.md in a directory that has none. *)
let filenames ~claude = if claude then [ "AGENTS.md"; "CLAUDE.md" ] else [ "AGENTS.md" ]

(* Directories from [start] upward, stopping inclusively at [stop]. *)
let ancestors ~start ~stop =
  let rec go dir acc =
    let dir = normalize dir in
    let acc = dir :: acc in
    if Option.map normalize stop = Some dir then List.rev acc
    else
      let parent = Filename.dirname dir in
      if parent = dir then List.rev acc else go parent acc
  in
  go start []

let read_first targets =
  let rec go = function
    | [] -> Missing
    | target :: rest -> (
        match read_file target with Missing -> go rest | outcome -> outcome)
  in
  go targets

type discovered = { files : file list; unavailable : bool }

(* Nearest directory first; per directory the first existing name wins. *)
let discover_up ~start ~stop ~names ?(exclude = []) () =
  let outcomes =
    List.map
      (fun dir ->
        read_first
          (List.filter
             (fun target -> not (List.mem target exclude))
             (List.map (join dir) names)))
      (ancestors ~start ~stop)
  in
  {
    files =
      List.filter_map (function Found file -> Some file | _ -> None) outcomes;
    unavailable = List.exists (function Unavailable -> true | _ -> false) outcomes;
  }

(* ~/.claude/CLAUDE.md stands in for the global AGENTS.md when it is missing. *)
let global_files ~config_dir ~home ~claude =
  resolve (join config_dir "AGENTS.md")
  :: (if claude then [ resolve (join home ".claude/CLAUDE.md") ] else [])

let global_source ~config_dir ~home ~claude =
  match read_first (global_files ~config_dir ~home ~claude) with
  | Found file -> { files = [ file ]; unavailable = false }
  | Missing -> { files = []; unavailable = false }
  | Unavailable -> { files = []; unavailable = true }

let render files =
  String.concat "\n\n"
    (List.map (fun file -> "Instructions from: " ^ file.path ^ "\n" ^ file.content) files)

let removed_text = "Previously loaded instructions no longer apply."

let render_update previous current =
  let find path files = List.find_opt (fun file -> file.path = path) files in
  let removed =
    List.filter (fun file -> find file.path current = None) previous
    |> List.map (fun file ->
           "The instructions from " ^ file.path ^ " no longer apply.")
  in
  let added =
    List.filter (fun file -> find file.path previous = None) current
    |> List.map (fun file -> "New instructions apply from:\n" ^ render [ file ])
  in
  let changed =
    List.filter_map
      (fun after ->
        match find after.path previous with
        | Some before when before.content <> after.content ->
            let patch =
              (Tool_edit.file_diff after.path before.content after.content).patch
            in
            let hunk =
              match String.index_opt patch '@' with
              | Some index -> String.trim (String.sub patch index (String.length patch - index))
              | None -> String.trim patch
            in
            let diff =
              "The instructions from " ^ after.path
              ^ " changed. Here's the diff:\n```diff\n" ^ hunk ^ "\n```"
            in
            let replacement = "The instructions changed:\n" ^ render [ after ] in
            Some (if String.length diff < String.length replacement then diff else replacement)
        | _ -> None)
      current
  in
  match removed @ added @ changed with
  | [] -> None
  | parts -> Some (String.concat "\n\n" parts)

(* --- configured instruction sources (paths, globs, URLs) --- *)

let is_url source =
  let prefix length text =
    String.length source >= length && String.sub source 0 length = text
  in
  prefix 7 "http://" || prefix 8 "https://"

let has_glob text =
  String.exists (fun c -> c = '*' || c = '?' || c = '[') text

(* Segment-wise glob: [*] and [?] stay within a segment, [**] crosses. *)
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

(* All files under [base] whose path relative to [base] matches [pattern]. *)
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

(* Relative patterns search upward from the location to the project root;
   without project discovery they resolve against the global config dir. *)
let match_configured ~home ~start ~root ~project ~global_enabled ~config_dir
    source =
  let expanded =
    if String.length source >= 2 && String.sub source 0 2 = "~/" then
      join home (String.sub source 2 (String.length source - 2))
    else source
  in
  if String.length expanded > 0 && expanded.[0] = '/' then
    let directory = Filename.dirname expanded in
    if is_dir directory then
      scan_pattern directory (Filename.basename expanded)
    else scan_pattern "/" (String.sub expanded 1 (String.length expanded - 1))
  else if project then
    List.concat_map
      (fun dir -> scan_pattern dir expanded)
      (ancestors ~start ~stop:(Some root))
  else if not global_enabled then []
  else scan_pattern config_dir expanded

type options = { project : bool; global : bool; claude : bool }

let default_options = { project = true; global = true; claude = true }

(* Injection order: global, then project nearest-to-farthest, then the
   configured [instructions] entries in order (each source's matches
   sorted). A later file with an already-seen path replaces its content
   but keeps the first position, like the original editor Map. *)
let load ?(options = default_options) ?(configured = [])
    ?(fetch_remote = fun _ -> None) ~(paths : Global_paths.t) ~start ~root ()
    =
  let start = resolve start and root = resolve root in
  let home = resolve paths.home in
  let project =
    options.project && contains_directory root start
  in
  let stop = if contains_directory home start then home else root in
  let global =
    if options.global then
      global_source ~config_dir:paths.config ~home ~claude:options.claude
    else { files = []; unavailable = false }
  in
  let project_files =
    if project then
      discover_up ~start ~stop:(Some stop)
        ~names:(filenames ~claude:options.claude)
        ~exclude:
          (if options.global then []
           else global_files ~config_dir:paths.config ~home ~claude:options.claude)
        ()
    else { files = []; unavailable = false }
  in
  let seen = Hashtbl.create 16 in
  let configured_files = ref [] in
  let configured_unavailable = ref false in
  let sources =
    List.fold_left
      (fun acc source -> if List.mem source acc then acc else acc @ [ source ])
      [] configured
  in
  List.iter
    (fun source ->
      if is_url source then
        match fetch_remote source with
        | Some content ->
            configured_files := !configured_files @ [ { path = source; content } ]
        | None -> ()
      else
        let matches =
          match_configured ~home ~start ~root ~project
            ~global_enabled:options.global ~config_dir:paths.config source
          |> List.sort String.compare
        in
        List.iter
          (fun item ->
            let resolved = resolve item in
            if not (Hashtbl.mem seen resolved) then begin
              Hashtbl.add seen resolved ();
              match read_file resolved with
              | Found file -> configured_files := !configured_files @ [ file ]
              | Missing -> ()
              | Unavailable -> configured_unavailable := true
            end)
          matches)
    sources;
  if global.unavailable || project_files.unavailable || !configured_unavailable
  then Error `Unavailable
  else
    let all = global.files @ project_files.files @ !configured_files in
    let order = ref [] in
    let by_path = Hashtbl.create 16 in
    List.iter
      (fun file ->
        if not (Hashtbl.mem by_path file.path) then
          order := !order @ [ file.path ];
        Hashtbl.replace by_path file.path file)
      all;
    Ok (List.map (Hashtbl.find by_path) !order)

(* --- skills --- *)

type skill = {
  id : string;
  name : string;
  description : string option;
  autoinvoke : bool option;
  path : string;
  content : string;
}

type source =
  | Directory_source of string
  | Url_source of string
  | Embedded_source of skill

let source_key = function
  | Directory_source path -> "directory:" ^ path
  | Url_source url -> "url:" ^ url
  | Embedded_source skill -> "embedded:" ^ skill.id

let is_safe_segment value =
  value <> "" && value <> "." && value <> ".."
  && not (String.exists (fun c -> c = '/' || c = '\\' || c = '\000') value)

let is_safe_relative_path value =
  value <> ""
  && not
       (String.exists
          (fun c -> c = '\\' || c = '\000' || c = '?' || c = '#')
          value)
  && not (is_url value)
  && not (String.length value > 0 && value.[0] = '/')
  && List.for_all is_safe_segment (String.split_on_char '/' value)

let uri ?file id =
  match file with None -> "skill://" ^ id | Some file -> "skill://" ^ id ^ "/" ^ file

let is_uri value =
  String.length value >= 8 && String.sub value 0 8 = "skill://"

type address = { address_id : string; file : string option; address_uri : string }

let parse_address value =
  if not (is_uri value) then None
  else
    let trimmed =
      let rest = String.sub value 8 (String.length value - 8) in
      let rec strip text =
        if text <> "" && text.[String.length text - 1] = '/' then
          strip (String.sub text 0 (String.length text - 1))
        else text
      in
      strip rest
    in
    match String.index_opt trimmed '/' with
    | None ->
        if is_safe_segment trimmed then
          Some { address_id = trimmed; file = None; address_uri = uri trimmed }
        else None
    | Some slash ->
        let id = String.sub trimmed 0 slash in
        let file =
          String.sub trimmed (slash + 1) (String.length trimmed - slash - 1)
        in
        if is_safe_segment id && is_safe_relative_path file then
          Some { address_id = id; file = Some file; address_uri = uri ~file id }
        else None

(* Config entries contribute [<dir>/skill] and [<dir>/skills]; configured
   [skills] items are URLs, [~/] paths, or paths relative to the location. *)
let resolve_sources ~config_directories ~configured ~home ~location =
  let result = ref [] in
  let add source =
    if not (List.exists (fun item -> source_key item = source_key source) !result)
    then result := !result @ [ source ]
  in
  List.iter
    (fun directory ->
      add (Directory_source (join directory "skill"));
      add (Directory_source (join directory "skills")))
    config_directories;
  List.iter
    (fun item ->
      if is_url item then add (Url_source item)
      else
        let expanded =
          if String.length item >= 2 && String.sub item 0 2 = "~/" then
            join home (String.sub item 2 (String.length item - 2))
          else item
        in
        add
          (Directory_source
             (if String.length expanded > 0 && expanded.[0] = '/' then expanded
              else join location expanded)))
    configured;
  !result

(* The .claude/.agents compatibility roots load [<root>/skills] each. *)
let compatibility_directories ~claude ~agents =
  List.map (fun root -> join root "skills") (claude @ agents)

let ignored_directories = [ "node_modules"; ".git"; ".venv"; "venv"; "__pycache__" ]

(* Breadth-first scan to depth 6: a directory containing SKILL.md yields it
   and is not descended into; loose [.md] files count only at the root;
   dot entries and ignored directories are skipped; symlinks are followed. *)
let scan_skills root =
  let files = ref [] in
  let queue = Queue.create () in
  Queue.add (root, 0) queue;
  while not (Queue.is_empty queue) do
    let directory, depth = Queue.pop queue in
    let entries =
      try Array.to_list (Sys.readdir directory) with Sys_error _ -> []
    in
    let children =
      List.filter_map
        (fun name ->
          if name = "" || name.[0] = '.' || List.mem name ignored_directories
          then None
          else
            let target = join directory name in
            if is_dir target then Some (name, target, `Directory)
            else if Sys.file_exists target then Some (name, target, `File)
            else None)
        entries
    in
    match
      List.find_opt
        (fun (name, _, kind) -> kind = `File && name = "SKILL.md")
        children
    with
    | Some (_, path, _) -> files := path :: !files
    | None ->
        if depth = 0 then
          List.iter
            (fun (name, path, kind) ->
              if kind = `File && Filename.check_suffix name ".md" then
                files := path :: !files)
            children;
        if depth < 6 then
          List.iter
            (fun (_, path, kind) ->
              if kind = `Directory then Queue.add (path, depth + 1) queue)
            children
  done;
  List.sort String.compare !files

(* --- frontmatter (gray-matter YAML subset, config/markdown.ts) ---
   Valid YAML flow collections parse as collections; a leading bracketed
   or braced tag with trailing text, and unquoted-colon values, recover
   as plain strings (the sanitize fallback); unclosed or mismatched
   flow collections are unparseable. *)

type yaml_value =
  | YString of string
  | YBool of bool
  | YNumber of float
  | YNull
  | YList of yaml_value list
  | YMap of (string * yaml_value) list
  | YOther
  | YInvalid

let trim = String.trim

let yaml_unquote value =
  if
    String.length value >= 2
    && value.[0] = '"'
    && value.[String.length value - 1] = '"'
  then
    Some
      (try Scanf.unescaped (String.sub value 1 (String.length value - 2))
       with _ -> String.sub value 1 (String.length value - 2))
  else if
    String.length value >= 2
    && value.[0] = '\''
    && value.[String.length value - 1] = '\''
  then
    let inner = String.sub value 1 (String.length value - 2) in
    let buffer = Buffer.create (String.length inner) in
    let rec go index =
      if index < String.length inner then
        if
          inner.[index] = '\''
          && index + 1 < String.length inner
          && inner.[index + 1] = '\''
        then begin
          Buffer.add_char buffer '\'';
          go (index + 2)
        end
        else begin
          Buffer.add_char buffer inner.[index];
          go (index + 1)
        end
    in
    go 0;
    Some (Buffer.contents buffer)
  else None

(* Flow collection parser over one (possibly multi-line joined) value.
   Returns the value and the unconsumed rest, or [None] when the
   collection is unclosed or mismatched. *)
let parse_flow text =
  let length = String.length text in
  let pos = ref 0 in
  let skip_space () =
    let rec go () =
      if !pos < length then
        match text.[!pos] with
        | ' ' | '\t' | '\n' | '\r' ->
            incr pos;
            go ()
        | '#' ->
            while !pos < length && text.[!pos] <> '\n' do
              incr pos
            done;
            go ()
        | _ -> ()
    in
    go ()
  in
  let quoted () =
    let quote = text.[!pos] in
    incr pos;
    let buffer = Buffer.create 16 in
    let rec go () =
      if !pos >= length then None
      else
        let c = text.[!pos] in
        if quote = '"' && c = '\\' && !pos + 1 < length then begin
          Buffer.add_char buffer c;
          Buffer.add_char buffer text.[!pos + 1];
          pos := !pos + 2;
          go ()
        end
        else if c = quote then
          if quote = '\'' && !pos + 1 < length && text.[!pos + 1] = '\'' then begin
            Buffer.add_string buffer "''";
            pos := !pos + 2;
            go ()
          end
          else begin
            incr pos;
            Some (Buffer.contents buffer)
          end
        else begin
          Buffer.add_char buffer c;
          incr pos;
          go ()
        end
    in
    match go () with
    | None -> None
    | Some raw -> (
        match yaml_unquote (String.make 1 quote ^ raw ^ String.make 1 quote) with
        | Some value -> Some value
        | None -> Some raw)
  in
  let plain stop_chars =
    let start = !pos in
    while
      !pos < length
      && (not (String.contains stop_chars text.[!pos]))
      && not
           (text.[!pos] = '#'
           && !pos > start
           && (text.[!pos - 1] = ' ' || text.[!pos - 1] = '\t'))
    do
      incr pos
    done;
    trim (String.sub text start (!pos - start))
  in
  let rec value () =
    skip_space ();
    if !pos >= length then None
    else
      match text.[!pos] with
      | '[' -> sequence ()
      | '{' -> mapping ()
      | ('"' | '\'') as _quote -> (
          match quoted () with
          | Some text_value -> Some (YString text_value)
          | None -> None)
      | _ -> Some (yaml_plain (plain ",]}:"))
  and sequence () =
    incr pos;
    skip_space ();
    if !pos < length && text.[!pos] = ']' then begin
      incr pos;
      Some (YList [])
    end
    else
      let rec items acc =
        match value () with
        | None -> None
        | Some item -> (
            skip_space ();
            if !pos >= length then None
            else
              match text.[!pos] with
              | ',' ->
                  incr pos;
                  skip_space ();
                  if !pos < length && text.[!pos] = ']' then begin
                    incr pos;
                    Some (YList (List.rev (item :: acc)))
                  end
                  else items (item :: acc)
              | ']' ->
                  incr pos;
                  Some (YList (List.rev (item :: acc)))
              | _ -> None)
      in
      items []
  and mapping () =
    incr pos;
    skip_space ();
    if !pos < length && text.[!pos] = '}' then begin
      incr pos;
      Some (YMap [])
    end
    else
      let rec entries acc =
        skip_space ();
        let key =
          if !pos < length && (text.[!pos] = '"' || text.[!pos] = '\'') then
            quoted ()
          else
            let raw = plain ":,}" in
            if raw = "" then None else Some raw
        in
        match key with
        | None -> None
        | Some key -> (
            skip_space ();
            if !pos >= length || text.[!pos] <> ':' then None
            else begin
              incr pos;
              match value () with
              | None -> None
              | Some entry -> (
                  skip_space ();
                  if !pos >= length then None
                  else
                    match text.[!pos] with
                    | ',' ->
                        incr pos;
                        skip_space ();
                        if !pos < length && text.[!pos] = '}' then begin
                          incr pos;
                          Some (YMap (List.rev ((key, entry) :: acc)))
                        end
                        else entries ((key, entry) :: acc)
                    | '}' ->
                        incr pos;
                        Some (YMap (List.rev ((key, entry) :: acc)))
                    | _ -> None)
            end)
      in
      entries []
  and yaml_plain raw =
    if raw = "" || raw = "~" || List.mem raw [ "null"; "Null"; "NULL" ] then
      YNull
    else if List.mem raw [ "true"; "True"; "TRUE" ] then YBool true
    else if List.mem raw [ "false"; "False"; "FALSE" ] then YBool false
    else
      match float_of_string_opt raw with
      | Some number
        when String.exists (fun c -> (c >= '0' && c <= '9') || c = '.') raw
             && not
                  (String.exists
                     (fun c ->
                       not
                         ((c >= '0' && c <= '9')
                         || List.mem c [ '.'; '-'; '+'; 'e'; 'E' ]))
                     raw) ->
          YNumber number
      | _ -> YString raw
  in
  match value () with
  | None -> None
  | Some parsed ->
      skip_space ();
      let rest =
        if !pos >= length then ""
        else trim (String.sub text !pos (length - !pos))
      in
      let rest =
        if rest <> "" && rest.[0] = '#' then "" else rest
      in
      Some (parsed, rest)

(* Bracket scan mirroring config/markdown.ts scanFlow: quotes only open
   after a delimiter, a comment ends the scan. *)
type flow_status = Flow_closed of int | Flow_open | Flow_invalid

let scan_flow text =
  let length = String.length text in
  let stack = ref [] in
  let quote = ref None in
  let result = ref Flow_open in
  let index = ref 0 in
  while !result = Flow_open && !index < length do
    let c = text.[!index] in
    (match !quote with
     | Some '"' ->
         if c = '\\' then index := !index + 2
         else begin
           if c = '"' then quote := None;
           incr index
         end
     | Some '\'' ->
         if c = '\'' && !index + 1 < length && text.[!index + 1] = '\'' then
           index := !index + 2
         else begin
           if c = '\'' then quote := None;
           incr index
         end
     | _ ->
         if
           (c = '"' || c = '\'')
           && (!index = 0
              || String.contains " \t\n[{,:" text.[!index - 1])
         then begin
           quote := Some c;
           incr index
         end
         else if
           c = '#'
           && (!index = 0 || String.contains " \t\n" text.[!index - 1])
         then
           while !index < length && text.[!index] <> '\n' do
             incr index
           done
         else if c = '[' then begin
           stack := ']' :: !stack;
           incr index
         end
         else if c = '{' then begin
           stack := '}' :: !stack;
           incr index
         end
         else if c = ']' || c = '}' then
           match !stack with
           | top :: rest when top = c ->
               stack := rest;
               if rest = [] then result := Flow_closed !index
               else incr index
           | _ -> result := Flow_invalid
         else incr index)
  done;
  !result

(* Is this value an unclosed flow collection (more lines may close it)? *)
let flow_open value =
  let value = trim value in
  value <> ""
  && (value.[0] = '[' || value.[0] = '{')
  && scan_flow value = Flow_open

let yaml_scalar raw =
  let value = trim raw in
  if value = "" then YNull
  else if value.[0] = '[' || value.[0] = '{' then
    match scan_flow value with
    | Flow_invalid | Flow_open -> YInvalid
    | Flow_closed close ->
        let rest =
          trim
            (String.sub value (close + 1)
               (String.length value - close - 1))
        in
        if rest <> "" && rest.[0] <> '#' then
          (* A leading tag with trailing text recovers as a string. *)
          YString value
        else
          match parse_flow value with
          | Some (parsed, "") -> parsed
          | _ -> YInvalid
  else
    match yaml_unquote value with
    | Some text -> YString text
    | None ->
        let value =
          (* A trailing comment ends a plain scalar. *)
          let rec find index =
            if index + 1 >= String.length value then None
            else if value.[index] = ' ' && value.[index + 1] = '#' then
              Some index
            else find (index + 1)
          in
          match find 0 with
          | Some index -> trim (String.sub value 0 index)
          | None -> value
        in
        if value = "~" || List.mem value [ "null"; "Null"; "NULL" ] then YNull
        else if List.mem value [ "true"; "True"; "TRUE" ] then YBool true
        else if List.mem value [ "false"; "False"; "FALSE" ] then YBool false
        else
          match float_of_string_opt value with
          | Some number
            when String.exists
                   (fun c -> (c >= '0' && c <= '9') || c = '.')
                   value
                 && not
                      (String.exists
                         (fun c ->
                           not
                             ((c >= '0' && c <= '9')
                             || List.mem c [ '.'; '-'; '+'; 'e'; 'E' ]))
                         value) ->
              YNumber number
          | _ -> YString value

let rec yaml_to_json = function
  | YString value -> Json.String value
  | YBool value -> Json.Bool value
  | YNumber value ->
      Json.Number
        (if Float.is_integer value && abs_float value < 1e15 then
           string_of_int (int_of_float value)
         else
           let text = Printf.sprintf "%.15g" value in
           text)
  | YNull | YOther | YInvalid -> Json.Null
  | YList items -> Json.Array (List.map yaml_to_json items)
  | YMap entries ->
      Json.Object (List.map (fun (key, value) -> (key, yaml_to_json value)) entries)

type frontmatter = {
  fields : (string * yaml_value) list;
  metadata : (string * yaml_value) list;
}

(* Indentation-based YAML subset for frontmatter: block mappings and
   sequences, flow collections (possibly multi-line), block scalars,
   quoted and plain scalars. Returns [None] for unparseable
   frontmatter; no frontmatter yields empty fields and the whole
   content as body. *)
let parse_markdown content =
  let lines = String.split_on_char '\n' content in
  let strip_cr line =
    if line <> "" && line.[String.length line - 1] = '\r' then
      String.sub line 0 (String.length line - 1)
    else line
  in
  match lines with
  | first :: rest when strip_cr first = "---" -> (
      let rec find_close acc = function
        | [] -> None
        | line :: tail ->
            if strip_cr line = "---" || strip_cr line = "..." then
              Some (List.rev acc, tail)
            else find_close (strip_cr line :: acc) tail
      in
      match find_close [] rest with
      | None -> Some ({ fields = []; metadata = [] }, content)
      | Some (yaml_lines, body_lines) ->
          let indent_of line =
            let rec go index =
              if index < String.length line && line.[index] = ' ' then
                go (index + 1)
              else index
            in
            go 0
          in
          let is_blank line =
            let trimmed = trim line in
            trimmed = "" || trimmed.[0] = '#'
          in
          let lines = ref yaml_lines in
          let peek () =
            let rec skip = function
              | line :: tail when is_blank line -> skip tail
              | remaining -> remaining
            in
            lines := skip !lines;
            match !lines with line :: _ -> Some line | [] -> None
          in
          let advance () =
            match !lines with _ :: tail -> lines := tail | [] -> ()
          in
          let entry_of text =
            (* key: value, where the key is a plain or quoted token. *)
            let length = String.length text in
            if length > 0 && (text.[0] = '"' || text.[0] = '\'') then
              let quote = text.[0] in
              let rec close index =
                if index >= length then None
                else if text.[index] = quote then Some index
                else close (index + 1)
              in
              match close 1 with
              | Some index
                when index + 1 < length && text.[index + 1] = ':' ->
                  let key =
                    Option.value
                      (yaml_unquote (String.sub text 0 (index + 1)))
                      ~default:""
                  in
                  Some
                    ( key,
                      String.sub text (index + 2) (length - index - 2) )
              | _ -> None
            else
              match String.index_opt text ':' with
              | None -> None
              | Some colon ->
                  let key = trim (String.sub text 0 colon) in
                  if
                    key = ""
                    || String.exists
                         (fun c -> c = ' ' || c = '\t' || c = '[' || c = '{')
                         key
                  then None
                  else
                    Some
                      ( key,
                        String.sub text (colon + 1) (length - colon - 1) )
          in
          let block_scalar header indent =
            (* |- / | / >- / > with an optional comment; the body is the
               following indented (or blank) lines, dedented. *)
            let folded = String.length header > 0 && header.[0] = '>' in
            let strip_final =
              String.length header > 1 && header.[1] = '-'
            in
            let collected = ref [] in
            let block_indent = ref None in
            let rec collect () =
              match !lines with
              | [] -> ()
              | line :: tail ->
                  if trim line = "" then begin
                    collected := "" :: !collected;
                    lines := tail;
                    collect ()
                  end
                  else if indent_of line > indent then begin
                    (match !block_indent with
                     | None -> block_indent := Some (indent_of line)
                     | Some _ -> ());
                    collected := line :: !collected;
                    lines := tail;
                    collect ()
                  end
            in
            collect ();
            let dedent =
              match !block_indent with Some value -> value | None -> indent + 2
            in
            let body =
              List.rev !collected
              |> List.map (fun line ->
                     if String.length line >= dedent then
                       String.sub line dedent (String.length line - dedent)
                     else trim line)
            in
            let rec drop_trailing_blank = function
              | [] -> []
              | [ "" ] -> []
              | head :: tail -> head :: drop_trailing_blank tail
            in
            let body = drop_trailing_blank body in
            let text =
              if folded then String.concat " " (List.map trim body)
              else String.concat "\n" body
            in
            if strip_final || text = "" then text else text ^ "\n"
          in
          let rec parse_node indent =
            match peek () with
            | None -> Some YNull
            | Some line ->
                let line_indent = indent_of line in
                if line_indent < indent then Some YNull
                else
                  let text =
                    String.sub line line_indent
                      (String.length line - line_indent)
                  in
                  if text = "-" || String.length text >= 2 && String.sub text 0 2 = "- " then
                    parse_sequence line_indent
                  else if entry_of text <> None then parse_mapping line_indent
                  else None
          and parse_mapping indent =
            let rec entries acc =
              match peek () with
              | None -> Some (YMap (List.rev acc))
              | Some line ->
                  let line_indent = indent_of line in
                  if line_indent <> indent then Some (YMap (List.rev acc))
                  else
                    let text =
                      String.sub line line_indent
                        (String.length line - line_indent)
                    in
                    match entry_of text with
                    | None -> None
                    | Some (key, raw_value) -> (
                        advance ();
                        match parse_value indent (trim raw_value) with
                        | None -> None
                        | Some value -> entries ((key, value) :: acc))
            in
            entries []
          and parse_sequence indent =
            let rec items acc =
              match peek () with
              | None -> Some (YList (List.rev acc))
              | Some line ->
                  let line_indent = indent_of line in
                  let text =
                    if line_indent <= String.length line then
                      String.sub line line_indent
                        (String.length line - line_indent)
                    else ""
                  in
                  if
                    line_indent <> indent
                    || not
                         (text = "-"
                         || String.length text >= 2
                            && String.sub text 0 2 = "- ")
                  then Some (YList (List.rev acc))
                  else begin
                    advance ();
                    let item_text =
                      if text = "-" then ""
                      else trim (String.sub text 2 (String.length text - 2))
                    in
                    (* A mapping starting on the dash line continues at
                       the item's content indent. *)
                    let item_indent = indent + 2 in
                    match
                      if item_text = "" then parse_node (indent + 1)
                      else if entry_of item_text <> None then begin
                        lines :=
                          (String.make item_indent ' ' ^ item_text) :: !lines;
                        parse_mapping item_indent
                      end
                      else parse_value indent item_text
                    with
                    | None -> None
                    | Some value -> items (value :: acc)
                  end
            in
            items []
          and parse_value indent raw =
            if raw = "" then
              match peek () with
              | Some line when indent_of line > indent ->
                  parse_node (indent_of line)
              | _ -> Some YNull
            else if
              (raw.[0] = '|' || raw.[0] = '>')
              && (String.length raw = 1
                 || List.mem raw.[1] [ '-'; '+'; ' '; '#' ])
            then Some (YString (block_scalar raw indent))
            else if flow_open raw then begin
              (* Join following lines until the collection closes. *)
              let joined = ref raw in
              let rec join () =
                if not (flow_open !joined) then ()
                else
                  match !lines with
                  | [] -> ()
                  | line :: tail ->
                      lines := tail;
                      joined := !joined ^ "\n" ^ line;
                      join ()
              in
              join ();
              match yaml_scalar !joined with
              | YInvalid -> None
              | value -> Some value
            end
            else
              match yaml_scalar raw with
              | YInvalid -> None
              | value -> Some value
          in
          (match parse_node 0 with
           | Some (YMap fields) ->
               let metadata =
                 match List.assoc_opt "metadata" fields with
                 | Some (YMap entries) -> entries
                 | _ -> []
               in
               Some
                 ( { fields; metadata },
                   String.concat "\n" body_lines )
           | Some YNull when List.for_all is_blank yaml_lines ->
               Some
                 ( { fields = []; metadata = [] },
                   String.concat "\n" body_lines )
           | _ -> None))
  | _ -> Some ({ fields = []; metadata = [] }, content)

let boolean_value = function
  | YBool value -> Some value
  | YNumber number ->
      if number = 1. then Some true else if number = 0. then Some false else None
  | YString value -> (
      match String.lowercase_ascii (trim value) with
      | "true" | "yes" | "on" | "1" -> Some true
      | "false" | "no" | "off" | "0" -> Some false
      | _ -> None)
  | YNull | YOther | YInvalid | YList _ | YMap _ -> None

type parse_result =
  | Parsed of skill
  | Skipped_markdown
  | Skipped_frontmatter

let parse_skill_file ~directory ~filepath content =
  match parse_markdown content with
  | None -> Skipped_markdown
  | Some (frontmatter, body) -> (
      let field name = List.assoc_opt name frontmatter.fields in
      let string_field name =
        match field name with
        | None -> Ok None
        | Some (YString value) -> Ok (Some value)
        | Some _ -> Error ()
      in
      match (string_field "name", string_field "description") with
      | Error (), _ | _, Error () -> Skipped_frontmatter
      | Ok name, Ok description ->
          let id =
            if
              Filename.dirname filepath = directory
              && Filename.basename filepath <> "SKILL.md"
            then Filename.chop_suffix (Filename.basename filepath) ".md"
            else Filename.basename (Filename.dirname filepath)
          in
          let opencode_autoinvoke =
            match List.assoc_opt "opencode/autoinvoke" frontmatter.metadata with
            | Some value -> boolean_value value
            | None -> None
          in
          let disable_model_invocation =
            match field "disable-model-invocation" with
            | Some value -> boolean_value value
            | None -> None
          in
          let autoinvoke =
            match opencode_autoinvoke with
            | Some _ as value -> value
            | None -> (
                match disable_model_invocation with
                | Some true -> Some false
                | _ -> None)
          in
          Parsed
            {
              id;
              name = Option.value name ~default:id;
              description;
              autoinvoke;
              path = filepath;
              content = body;
            })

let load_skill_directory directory =
  List.filter_map
    (fun filepath ->
      match (try Some (read_bytes filepath) with Sys_error _ -> None) with
      | None | Some "" -> None
      | Some content -> (
          match parse_skill_file ~directory ~filepath content with
          | Parsed skill -> Some skill
          | Skipped_markdown | Skipped_frontmatter -> None))
    (scan_skills directory)

(* Later sources win by id, keeping the first position (editor Map). *)
let merge_skills groups =
  let order = ref [] in
  let by_id = Hashtbl.create 16 in
  List.iter
    (List.iter (fun skill ->
         if not (Hashtbl.mem by_id skill.id) then order := !order @ [ skill.id ];
         Hashtbl.replace by_id skill.id skill))
    groups;
  List.map (Hashtbl.find by_id) !order

let load_skills ?(pull = fun _ -> []) sources =
  merge_skills
    (List.map
       (function
         | Directory_source directory -> load_skill_directory directory
         | Url_source url ->
             List.concat_map load_skill_directory (pull url)
         | Embedded_source skill -> [ skill ])
       sources)

let available policy skills =
  List.filter
    (fun skill ->
      (Permission.evaluate policy "skill" skill.id).Permission.effect
      <> Permission.Deny)
    skills

(* --- skill guidance injected into the system prompt --- *)

let guidance_removed_text =
  "Skill guidance is no longer available. Do not use any previously listed skill."

let render_guidance skills =
  let summaries =
    skills
    |> List.filter_map (fun skill ->
           match skill.description with
           | Some description when skill.autoinvoke <> Some false ->
               Some (skill.id, skill.name, description)
           | _ -> None)
    |> List.sort (fun (a, _, _) (b, _, _) -> String.compare a b)
  in
  String.concat "\n"
    ([
       "Skills provide specialized instructions and workflows for specific tasks.";
       "Use the skill tool to load a skill when a task matches its description.";
       "The user may also invoke a skill directly. When that happens, its instructions appear in the conversation as a <skill_content> block, the same shape the skill tool returns. A skill that is already present this way does not need to be invoked again.";
     ]
    @
    if summaries = [] then [ "No skills are currently available." ]
    else
      [ "<available_skills>" ]
      @ List.concat_map
          (fun (id, name, description) ->
            [
              "  <skill>";
              "    <id>" ^ id ^ "</id>";
              "    <name>" ^ name ^ "</name>";
              "    <description>" ^ description ^ "</description>";
              "  </skill>";
            ])
          summaries
      @ [ "</available_skills>" ])

(* --- the skill tool --- *)

let tool_name = "skill"
let tool_id = "opencode.tool.skill"
let tool_codemode = false

let tool_description =
  "Load a specialized skill's instructions and resources into the current conversation when the task at hand matches its description.\n\nThe skill ID must match an available skill or a skill explicitly referenced by the user."

let tool_input_description =
  "The ID of an available skill or a skill explicitly referenced by the user"

let skill_directory skill =
  if is_uri skill.path then uri skill.id else Filename.dirname skill.path

let to_model_output skill files =
  let directory = skill_directory skill in
  String.concat "\n"
    ([
       "<skill_content name=\"" ^ skill.name ^ "\">";
       "# Skill: " ^ skill.name;
       "";
       trim skill.content;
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
    if Filename.basename skill.path = "SKILL.md" && not (is_uri skill.path) then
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

type tool_output = {
  directory : string;
  content : string;
  metadata_name : string;
  metadata_directory : string;
}

(* Permission action [skill], resources and save both the skill id. *)
let execute_tool ~skills ~authorize id =
  match List.find_opt (fun skill -> skill.id = id) skills with
  | None -> Error ("Unable to load skill " ^ id)
  | Some skill -> (
      match authorize ~action:tool_name ~resources:[ skill.id ] ~save:[ skill.id ] with
      | Error _ -> Error ("Unable to load skill " ^ id)
      | Ok () ->
          let directory, content = prepare skill in
          Ok
            {
              directory;
              content;
              metadata_name = skill.name;
              metadata_directory = directory;
            })

(* --- generic instruction sources (instructions/index.ts) ---
   One composable source over canonical JSON: the same representation
   that is hashed, stored, and replayed. Renderers returning [None]
   skip (undecodable or unrenderable historical values); a renderer
   returning empty text is an error, while a silent update is [None]. *)

type observed = Observed_value of Json.t | Observed_unavailable | Observed_removed

type 'a observed_input =
  | Input_value of 'a
  | Input_unavailable
  | Input_removed

type instruction_source = {
  source_key : string;
  read : unit -> observed;
  initial : Json.t -> string option;
  changed : Json.t -> Json.t -> string option;
  removed : Json.t -> string option;
}

exception Duplicate_instruction_key of string
exception Instruction_initialization_blocked of string list
exception Empty_instruction_render of string * string

let require_instruction_text key kind text =
  if text = "" then raise (Empty_instruction_render (key, kind)) else text

(* [make_source] closes a typed definition into one source: [encode]
   turns the read value into canonical JSON, [decode] recovers it for
   rendering ([None] skips). *)
let make_source ~key ~encode ~decode ~read ~initial ~changed ?removed () =
  let initial_text value =
    require_instruction_text key "initial" (initial value)
  in
  {
    source_key = key;
    read =
      (fun () ->
        match read () with
        | Input_value value -> Observed_value (encode value)
        | Input_unavailable -> Observed_unavailable
        | Input_removed -> Observed_removed);
    initial =
      (fun value ->
        match decode value with
        | None -> None
        | Some decoded -> Some (initial_text decoded));
    changed =
      (fun previous current ->
        match decode current with
        | None -> None
        | Some after -> (
            match decode previous with
            | None -> Some (initial_text after)
            | Some before -> (
                match changed before after with
                | None -> None
                | Some text ->
                    Some (require_instruction_text key "changed" text))));
    removed =
      (fun previous ->
        match (decode previous, removed) with
        | Some decoded, Some render -> (
            match render decoded with
            | None -> None
            | Some text -> Some (require_instruction_text key "removed" text))
        | _ -> None);
  }

let combine_sources groups =
  let sources = List.concat groups in
  let seen = ref [] in
  List.iter
    (fun source ->
      if List.mem source.source_key !seen then
        raise (Duplicate_instruction_key source.source_key);
      seen := source.source_key :: !seen)
    sources;
  sources

let read_sources sources =
  List.map (fun source -> (source.source_key, source.read ())) sources

(* Canonical JSON: object keys sorted, no whitespace
   (util/canonical-json.ts). *)
let rec canonical_json = function
  | Json.Array items ->
      "[" ^ String.concat "," (List.map canonical_json items) ^ "]"
  | Json.Object fields ->
      let fields =
        List.sort (fun (a, _) (b, _) -> String.compare a b) fields
      in
      "{"
      ^ String.concat ","
          (List.map
             (fun (key, value) ->
               Json.to_string (Json.String key) ^ ":" ^ canonical_json value)
             fields)
      ^ "}"
  | value -> Json.to_string value

let instruction_hash value =
  Provider_bedrock.sha256_hex (canonical_json value)

type admission = {
  delta : (string * [ `Hash of string | `Removed ]) list;
  blobs : (string * Json.t) list;
}

(* [previous] is the stored key -> hash map; [None] is initialization,
   which any unavailable source blocks. A removed source only deltas
   when it was previously stored; an absent source infers nothing. *)
let diff_sources observed previous =
  (match previous with
   | Some _ -> ()
   | None ->
       let blocked =
         List.filter_map
           (fun (key, value) ->
             match value with Observed_unavailable -> Some key | _ -> None)
           observed
       in
       if blocked <> [] then
         raise (Instruction_initialization_blocked blocked));
  let delta = ref [] in
  let blobs = ref [] in
  List.iter
    (fun (key, value) ->
      match value with
      | Observed_unavailable -> ()
      | Observed_removed -> (
          match previous with
          | Some stored when List.mem_assoc key stored ->
              delta := (key, `Removed) :: !delta
          | _ -> ())
      | Observed_value value ->
          let hash = instruction_hash value in
          let unchanged =
            match previous with
            | Some stored -> List.assoc_opt key stored = Some hash
            | None -> false
          in
          if not unchanged then begin
            delta := (key, `Hash hash) :: !delta;
            blobs := (hash, value) :: !blobs
          end)
    observed;
  { delta = List.rev !delta; blobs = List.rev !blobs }

let apply_hash_delta values delta =
  List.fold_left
    (fun acc (key, value) ->
      match value with
      | `Removed -> List.remove_assoc key acc
      | `Hash hash -> (key, hash) :: List.remove_assoc key acc)
    values delta

let render_initial_sources sources values =
  List.filter_map
    (fun source ->
      match List.assoc_opt source.source_key values with
      | None -> None
      | Some value -> (
          match source.initial value with
          | None -> None
          | Some text -> Some (source.source_key, text)))
    sources

let join_rendered rendered =
  String.concat "\n\n" (List.map snd rendered)

(* [delta] maps a key to its new value, or [None] for a removal. *)
let render_update_sources sources previous delta =
  List.filter_map
    (fun source ->
      match List.assoc_opt source.source_key delta with
      | None -> None
      | Some None -> (
          match List.assoc_opt source.source_key previous with
          | None -> None
          | Some stored -> source.removed stored)
      | Some (Some current) -> (
          match List.assoc_opt source.source_key previous with
          | Some stored -> source.changed stored current
          | None -> source.initial current))
    sources
  |> String.concat "\n\n"

type 'a keyed_diff = {
  added : 'a list;
  removed_entries : 'a list;
  changed_entries : ('a * 'a) list;
}

let diff_by_key previous current key changed =
  let current_keys = List.map key current in
  {
    added =
      List.filter (fun item -> not (List.mem_assoc (key item)
        (List.map (fun entry -> (key entry, entry)) previous))) current;
    removed_entries =
      List.filter (fun item -> not (List.mem (key item) current_keys)) previous;
    changed_entries =
      List.filter_map
        (fun item ->
          match
            List.find_opt (fun entry -> key entry = key item) previous
          with
          | Some before when changed before item -> Some (before, item)
          | _ -> None)
        current;
  }

(* listUpdate: added/changed/removed deltas, or the full list restated
   when no entry differs. *)
let list_update ~key ~changed ~entries ~render ~replaced ~added_text
    ~changed_text ~removed_text previous current =
  let diff = diff_by_key previous current key changed in
  if diff.added = [] && diff.changed_entries = [] && diff.removed_entries = []
  then replaced ^ "\n" ^ render current
  else
    String.concat "\n"
      ((if diff.added = [] then [] else added_text :: entries diff.added)
      @ (if diff.changed_entries = [] then []
         else changed_text :: entries (List.map snd diff.changed_entries))
      @
      if diff.removed_entries = [] then []
      else
        [
          removed_text
            (String.concat ", " (List.map key diff.removed_entries));
        ])

(* --- skill guidance source (skill/instructions.ts) --- *)

type skill_summary = { summary_id : string; summary_name : string; summary_description : string }

let guidance_summaries policy skills =
  available policy skills
  |> List.filter_map (fun skill ->
         match skill.description with
         | Some description when skill.autoinvoke <> Some false ->
             Some
               {
                 summary_id = skill.id;
                 summary_name = skill.name;
                 summary_description = description;
               }
         | _ -> None)
  |> List.sort (fun a b -> String.compare a.summary_id b.summary_id)

let guidance_entries summaries =
  List.concat_map
    (fun summary ->
      [
        "  <skill>";
        "    <id>" ^ summary.summary_id ^ "</id>";
        "    <name>" ^ summary.summary_name ^ "</name>";
        "    <description>" ^ summary.summary_description ^ "</description>";
        "  </skill>";
      ])
    summaries

let render_guidance_summaries summaries =
  String.concat "\n"
    ([
       "Skills provide specialized instructions and workflows for specific tasks.";
       "Use the skill tool to load a skill when a task matches its description.";
       "The user may also invoke a skill directly. When that happens, its instructions appear in the conversation as a <skill_content> block, the same shape the skill tool returns. A skill that is already present this way does not need to be invoked again.";
     ]
    @
    if summaries = [] then [ "No skills are currently available." ]
    else [ "<available_skills>" ] @ guidance_entries summaries @ [ "</available_skills>" ])

let render_guidance_update previous current =
  list_update
    ~key:(fun summary -> summary.summary_id)
    ~changed:(fun before after ->
      before.summary_name <> after.summary_name
      || before.summary_description <> after.summary_description)
    ~entries:guidance_entries ~render:render_guidance_summaries
    ~replaced:
      "The available skills have changed. This list supersedes the previous available skills list."
    ~added_text:"New skills are available in addition to those previously listed:"
    ~changed_text:
      "The following skills have changed. Each entry replaces the previously listed skill with the same ID:"
    ~removed_text:(fun ids ->
      "The following skill IDs are no longer available and must not be used: "
      ^ ids ^ ".")
    previous current

let summary_to_json summary =
  Json.Object
    [
      ("id", Json.String summary.summary_id);
      ("name", Json.String summary.summary_name);
      ("description", Json.String summary.summary_description);
    ]

let summary_of_json value =
  match
    ( Option.bind (Json.find "id" value) Json.as_string,
      Option.bind (Json.find "name" value) Json.as_string,
      Option.bind (Json.find "description" value) Json.as_string )
  with
  | Some summary_id, Some summary_name, Some summary_description ->
      Some { summary_id; summary_name; summary_description }
  | _ -> None

(* An empty available list is an observed removal, so initial guidance
   is omitted entirely rather than rendering the empty list. *)
let guidance_source policy skills =
  let summaries = guidance_summaries policy skills in
  make_source ~key:"core/skill-guidance"
    ~encode:(fun summaries -> Json.Array (List.map summary_to_json summaries))
    ~decode:(function
      | Json.Array items ->
          let decoded = List.map summary_of_json items in
          if List.for_all Option.is_some decoded then
            Some (List.filter_map Fun.id decoded)
          else None
      | _ -> None)
    ~read:(fun () ->
      if summaries = [] then Input_removed else Input_value summaries)
    ~initial:render_guidance_summaries
    ~changed:(fun previous current ->
      Some (render_guidance_update previous current))
    ~removed:(fun _ -> Some guidance_removed_text)
    ()
