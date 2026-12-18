(* MCP-origin skills, mirroring opencode's
   packages/core/src/plugin/mcp-skill.ts: skills connected MCP
   servers list register as [<server>:<name>], and
   [<server>:<SKILL.md uri>] resolves through skills/get without
   listing. Nothing is read until a skill or one of its files is
   used; verified files are kept in memory by server, skill and
   digest, so a skill whose SKILL.md was loaded once lists its
   content. *)

type served = {
  server : string;
  entry : Mcp.skill;
  name : string;
  description : string;
  (* Digest of its SKILL.md. *)
  manifest : string;
  (* Its other files, with their digests. *)
  files : (string * string) list;
  (* sha256 over server, URI and every listed file's URI and digest. *)
  version : string;
}

type rejection = Dynamic | No_manifest

type parsed =
  | Served of served
  | Rejected of { server : string; uri : string; reason : rejection }

let manifest_name = "SKILL.md"

(* Skill.parseFilePath: a safe relative path, no dot segments. *)
let parse_file_path value =
  if Instructions.is_safe_relative_path value then Some value else None

(* Parses one entry a server lists into a skill whose files are
   known by path and digest. Files outside the skill's folder, or
   with paths that aren't safe, aren't part of it. *)
let parse_entry ~server (entry : Mcp.skill) =
  let rejected reason = Rejected { server; uri = entry.uri; reason } in
  match entry.resources with
  | `Dynamic -> rejected Dynamic
  | `Files resources ->
      let root =
        match String.rindex_opt entry.uri '/' with
        | Some index -> String.sub entry.uri 0 (index + 1)
        | None -> ""
      in
      let listed =
        List.filter_map
          (fun (resource : Mcp.skill_file_entry) ->
            if
              String.length resource.uri >= String.length root
              && String.sub resource.uri 0 (String.length root) = root
            then
              Option.map
                (fun file -> (file, resource.digest))
                (parse_file_path
                   (String.sub resource.uri (String.length root)
                      (String.length resource.uri - String.length root)))
            else None)
          resources
      in
      (match List.assoc_opt manifest_name listed with
      | None -> rejected No_manifest
      | Some manifest ->
          let name =
            match entry.frontmatter with
            | Json.Object fields -> (
                match List.assoc_opt "name" fields with
                | Some (Json.String name) -> name
                | _ -> "")
            | _ -> ""
          in
          let description =
            match entry.frontmatter with
            | Json.Object fields -> (
                match List.assoc_opt "description" fields with
                | Some (Json.String description) -> description
                | _ -> "")
            | _ -> ""
          in
          let version_input =
            (server :: entry.uri
            :: (resources
               |> List.map (fun (resource : Mcp.skill_file_entry) ->
                      resource.uri ^ " " ^ resource.digest)
               |> List.sort String.compare))
            |> List.map (fun part ->
                   string_of_int (String.length part) ^ ":" ^ part)
            |> String.concat ""
          in
          Served
            {
              server;
              entry;
              name;
              description;
              manifest;
              files =
                List.filter (fun (file, _) -> file <> manifest_name) listed;
              version =
                "sha256:" ^ Provider_bedrock.sha256_hex version_input;
            })

(* The entries that parse; the rest are reported with why. *)
let accept entries =
  let parsed =
    List.map (fun (server, entry) -> parse_entry ~server entry) entries
  in
  ( List.filter_map
      (function Served skill -> Some skill | Rejected _ -> None)
      parsed,
    List.filter_map
      (function
        | Rejected { server; uri; reason } -> Some (server, uri, reason)
        | Served _ -> None)
      parsed )

(* A server name as an ID's first part, which can't hold a path
   separator: uber/gateway becomes uber%2Fgateway. *)
let label server =
  server
  |> String.split_on_char '/'
  |> String.concat "%2F"
  |> String.split_on_char '\\'
  |> String.concat "%5C"

let path_segments uri =
  let without_scheme =
    let rec find i =
      if i + 2 >= String.length uri then None
      else if String.sub uri i 3 = "://" then Some (i + 3)
      else find (i + 1)
    in
    match find 0 with
    | Some start -> String.sub uri start (String.length uri - start)
    | None -> uri
  in
  let without_manifest =
    let suffix = "/SKILL.md" in
    if
      String.length without_scheme >= String.length suffix
      && String.sub without_scheme
           (String.length without_scheme - String.length suffix)
           (String.length suffix)
         = suffix
    then
      String.sub without_scheme 0
        (String.length without_scheme - String.length suffix)
    else without_scheme
  in
  String.split_on_char '/' without_manifest

(* [<server>:<name>] for each skill. Same-named skills of one server
   are told apart by the trailing path segments that differ, joined
   with [.]; paths that never differ also get a hash of the URI. *)
let ids listed =
  let groups = ref [] in
  List.iter
    (fun skill ->
      let id = label skill.server ^ ":" ^ skill.name in
      match List.assoc_opt id !groups with
      | Some group -> group := !group @ [ skill ]
      | None -> groups := !groups @ [ (id, ref [ skill ]) ])
    listed;
  List.concat_map
    (fun (id, group) ->
      match !group with
      | [ skill ] -> [ (skill, id) ]
      | group ->
          let segments =
            List.map (fun skill -> path_segments skill.entry.uri) group
          in
          let longest =
            List.fold_left
              (fun acc parts -> max acc (List.length parts))
              0 segments
          in
          let trailing parts count =
            let drop = max 0 (List.length parts - count) in
            parts
            |> List.filteri (fun i _ -> i >= drop)
            |> String.concat "."
          in
          let rec candidate index =
            if index >= longest then None
            else
              let labels =
                List.map (fun parts -> trailing parts (index + 2)) segments
              in
              let unique =
                List.length
                  (List.sort_uniq String.compare labels)
                = List.length labels
              in
              if unique then Some labels else candidate (index + 1)
          in
          let labels =
            match candidate 0 with
            | Some labels -> labels
            | None ->
                List.map2
                  (fun skill parts ->
                    String.concat "." parts
                    ^ "."
                    ^ String.sub
                        (Provider_bedrock.sha256_hex skill.entry.uri)
                        0 8)
                  group segments
          in
          List.map2
            (fun skill label_text ->
              (skill, label skill.server ^ ":" ^ label_text))
            group labels)
    !groups

(* A skill addressed as [<server>:<SKILL.md uri>]. *)
let address value =
  match String.index_opt value ':' with
  | None | Some 0 -> None
  | Some colon ->
      let uri =
        String.sub value (colon + 1) (String.length value - colon - 1)
      in
      let scheme_ok =
        match String.index_opt uri ':' with
        | Some index when index > 0 ->
            let scheme = String.sub uri 0 index in
            String.length uri > index + 1
            && scheme.[0] >= 'A'
            && (scheme.[0] <= 'Z' || scheme.[0] >= 'a')
            && scheme.[0] <= 'z'
            && String.for_all
                 (fun c ->
                   (c >= 'A' && c <= 'Z')
                   || (c >= 'a' && c <= 'z')
                   || (c >= '0' && c <= '9')
                   || c = '+' || c = '.' || c = '-')
                 scheme
        | _ -> false
      in
      if
        String.length uri >= 9
        && String.sub uri (String.length uri - 9) 9 = "/SKILL.md"
        && scheme_ok
      then Some (String.sub value 0 colon, uri)
      else None

(* --- registry state (the plugin's transform + resolver) --- *)

type read_result = { body : string option; bytes : string }

type registry = {
  mutable listed : served list;
  mutable confirmed : served list;
  (* The ID each skill registered under, by server and URI. *)
  registered : (string, string) Hashtbl.t;
  cache : (string, read_result) Hashtbl.t;
  (* mcp.readSkill / mcp.getSkill, injected by the host wiring. *)
  read_skill :
    server:string ->
    entry:Mcp.skill ->
    file:string option ->
    (read_result, [ `Mismatch of string * string | `Failed of string ]) result;
  get_skill : server:string -> uri:string -> (Mcp.skill, string) result;
}

let key server uri = server ^ " " ^ uri

let cache_key skill digest file =
  skill.server ^ " " ^ skill.entry.uri ^ " "
  ^ Option.value file ~default:manifest_name
  ^ " " ^ digest

let create ~read_skill ~get_skill entries =
  let listed, _rejected = accept entries in
  {
    listed;
    confirmed = [];
    registered = Hashtbl.create 16;
    cache = Hashtbl.create 16;
    read_skill;
    get_skill;
  }

(* Registered skills with their IDs: listed first, then confirmed
   (named by whole path, so they never take a listed skill's ID).
   Unsafe or already-taken IDs are skipped. *)
let registrations registry =
  Hashtbl.clear registry.registered;
  let confirmed =
    List.map
      (fun skill ->
        ( skill,
          label skill.server ^ ":"
          ^ String.concat "." (path_segments skill.entry.uri) ))
      registry.confirmed
  in
  let taken = ref [] in
  List.filter_map
    (fun (skill, id) ->
      if
        (not (Instructions.is_safe_segment id))
        || List.mem id !taken
      then None
      else (
        taken := id :: !taken;
        Hashtbl.replace registry.registered
          (key skill.server skill.entry.uri)
          id;
        Some (skill, id)))
    (ids registry.listed @ confirmed)

(* SkillsChanged for one server: equal versions mean the same list;
   otherwise confirmed skills of that server clear and the listed
   set is replaced. Returns whether a reload is needed. *)
let skills_changed registry ~server entries =
  let listed, _ = accept entries in
  let next = List.filter (fun skill -> skill.server = server) listed in
  let before =
    registry.listed
    |> List.filter (fun skill -> skill.server = server)
    |> List.map (fun skill -> skill.version)
  in
  if next <> [] && List.map (fun skill -> skill.version) next = before then
    false
  else (
    registry.confirmed <-
      List.filter (fun skill -> skill.server <> server) registry.confirmed;
    registry.listed <-
      List.filter (fun skill -> skill.server <> server) registry.listed
      @ next;
    true)

(* Read one verified file, cached by server/skill/digest. Errors
   carry the LoadError reason shape. *)
let read registry skill id digest file =
  let cache_key = cache_key skill digest file in
  match Hashtbl.find_opt registry.cache cache_key with
  | Some cached -> Ok cached
  | None -> (
      match
        registry.read_skill ~server:skill.server ~entry:skill.entry ~file
      with
      | Ok result ->
          Hashtbl.replace registry.cache cache_key result;
          Ok result
      | Error (`Mismatch (check, detail)) ->
          ignore check;
          Error
            (Printf.sprintf "Failed to load %s of skill %s: %s"
               (Option.value file ~default:manifest_name)
               id detail)
      | Error (`Failed detail) ->
          Error
            (Printf.sprintf "Failed to load %s of skill %s: %s"
               (Option.value file ~default:manifest_name)
               id detail))

(* Materialize one registered skill: content is the cached SKILL.md
   body when loaded once, else read now (and cached). *)
let materialize registry (skill, id) =
  let content =
    match
      Hashtbl.find_opt registry.cache
        (cache_key skill skill.manifest None)
    with
    | Some cached -> Ok (Option.value cached.body ~default:"")
    | None ->
        Result.map
          (fun result -> Option.value result.body ~default:"")
          (read registry skill id skill.manifest None)
  in
  Result.map
    (fun content ->
      Instructions.register_origin_version id skill.version;
      {
        Instructions.id;
        name = id;
        description =
          (if skill.description = "" then None else Some skill.description);
        autoinvoke = None;
        path = Instructions.uri ~file:manifest_name id;
        content;
        (* Virtual files besides SKILL.md, by path; bodies load on
           use through the registry, not through the record. *)
        files = List.map (fun (file, _digest) -> (file, "")) skill.files;
        origin_server = Some skill.server;
      })
    content

let skills registry =
  registrations registry
  |> List.filter_map (fun registration ->
         match materialize registry registration with
         | Ok skill -> Some skill
         | Error _ -> None)

(* The resolver: [<server>:<SKILL.md uri>] confirms through
   skills/get, registers, and answers the ID. *)
let resolve registry id =
  match address id with
  | None -> Ok None
  | Some (server, uri) -> (
      ignore (registrations registry);
      match Hashtbl.find_opt registry.registered (key server uri) with
      | Some known -> Ok (Some known)
      | None -> (
          match registry.get_skill ~server ~uri with
          | Error detail ->
              Error
                (Printf.sprintf
                   "MCP server \"%s\" did not confirm %s: %s" server uri
                   detail)
          | Ok entry ->
              let accepted, _ = accept [ (server, entry) ] in
              registry.confirmed <- registry.confirmed @ accepted;
              ignore (registrations registry);
              Ok
                (Hashtbl.find_opt registry.registered
                   (key server entry.uri))))
