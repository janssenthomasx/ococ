(* Config watch plan (core/src/config/watch.ts, read as plain text):
   which directories to watch recursively and which parent entries
   to watch so missing config candidates appearing/disappearing is
   observable. The watcher itself stays with the caller. *)

type target =
  | Directory of { path : string; ignore : string list }
  | Entries of { path : string; names : string list }

(* FSUtil.ignoredDirectories / ignoreGlobs (util/fs-util.ts). *)
let ignored_directories =
  [ "node_modules"; ".git"; ".venv"; "venv"; "__pycache__" ]

let ignore_globs =
  ignored_directories
  @ [ "**/{" ^ String.concat "," ignored_directories ^ "}/**" ]

(* FSUtil.contains: child is parent itself or under it. *)
let contains parent child =
  let parent = Config_discovery.normalize parent in
  let child = Config_discovery.normalize child in
  child = parent
  || (String.length child > String.length parent
      && String.sub child 0 (String.length parent) = parent
      && (parent = "/" || child.[String.length parent] = '/'))

let plan (sources : Config_discovery.sources) =
  let directories =
    (match sources.system with
     | Some (path, true) -> [ path ]
     | _ -> [])
    @ (match sources.global with Some path -> [ path ] | None -> [])
    @ List.filter_map
        (fun (path, present) -> if present then Some path else None)
        sources.project
  in
  let files =
    (match sources.system with Some (path, _) -> [ path ] | None -> [])
    @ sources.direct
    @ List.map fst sources.project
    @ sources.claude @ sources.agents
    @ (match sources.explicit with Some path -> [ path ] | None -> [])
  in
  (* Keep a parent watch for each root so deletion/recreation is
     observable; files already covered by a directory watch (other
     than the directory itself) need no parent entry. *)
  let uncovered =
    List.filter
      (fun file ->
        not
          (List.exists
             (fun directory -> file <> directory && contains directory file)
             directories))
      files
  in
  let parents =
    List.fold_left
      (fun acc file ->
        let parent = Filename.dirname file in
        let name = Filename.basename file in
        match List.assoc_opt parent acc with
        | Some names ->
            (parent, if List.mem name names then names else names @ [ name ])
            :: List.remove_assoc parent acc
        | None -> acc @ [ (parent, [ name ]) ])
      [] uncovered
  in
  (* Map.groupBy keeps first-seen parent order; the fold above keeps
     it too except a repeated parent moves to the front, so rebuild
     in first-seen order. *)
  let parents =
    let seen = ref [] in
    List.filter_map
      (fun file ->
        let parent = Filename.dirname file in
        if List.mem parent !seen then None
        else begin
          seen := parent :: !seen;
          Option.map (fun names -> (parent, names)) (List.assoc_opt parent parents)
        end)
      uncovered
  in
  let targets =
    List.map
      (fun path -> Directory { path; ignore = ignore_globs })
      directories
    @ List.map
        (fun (path, names) ->
          Entries { path; names = List.sort String.compare names })
        parents
  in
  (* The original keys the map by JSON.stringify(target): identical
     targets collapse, first position wins. *)
  let seen = ref [] in
  List.filter
    (fun target ->
      if List.mem target !seen then false
      else begin
        seen := target :: !seen;
        true
      end)
    targets

(* ConfigWatch.inputs: paths whose content or presence feeds the
   loaded config. Case-insensitive everywhere. [real_path] resolves
   reference files (identity when resolution fails, as in the
   original orElseSucceed). *)
let inputs ?(real_path = fun path -> path)
    (sources : Config_discovery.sources) references =
  let key file =
    String.lowercase_ascii (Config_discovery.normalize file)
  in
  let roots =
    (match sources.system with Some (path, _) -> [ path ] | None -> [])
    @ (match sources.global with Some path -> [ path ] | None -> [])
    @ List.map fst sources.project
  in
  let paths =
    roots
    @ List.concat_map
        (fun root ->
          List.map (fun name -> Config_discovery.join root name)
            Config_discovery.names)
        roots
    @ sources.direct @ sources.claude @ sources.agents
    @ (match sources.explicit with Some path -> [ path ] | None -> [])
    @ references @ List.map real_path references
    |> List.map key
  in
  fun file -> List.mem (key file) paths
