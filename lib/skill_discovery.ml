(* Remote skill discovery, mirroring packages/core/src/skill/discovery.ts:
   pull(url) fetches <base>index.json ({skills:[{name,version?,files[]}]}),
   downloads each skill's files into <cache>/skills/<sha1(base)>/<name>,
   and returns the roots that actually contain SKILL.md or <name>.md.

   Semantics copied bug-for-bug:
   - index fetch/parse failure returns [] without consulting the cache
     (a restart while offline loses remote skills even if cached);
   - a skill whose name is unsafe, whose files lack the manifest, or
     with any unsafe/cross-origin file is skipped whole, with no file
     requests issued for it;
   - no version, or version matching .opencode-version: fill in missing
     files in place (existing files are never refreshed, stale files
     stay, a single non-manifest failure is tolerated);
   - version changed: download everything into a staging directory and
     atomically swap it in only when every file and the manifest are
     present; any failure keeps the old cache untouched;
   - HTTP failures (including non-2xx) are retried twice with
     exponential backoff and then swallowed with a log line. *)

type fetch = url:string -> headers:(string * string) list -> (int * string) option

let log_error message =
  try
    let paths = Global_paths.current () in
    Global_paths.mkdir_p paths.Global_paths.log;
    let channel =
      open_out_gen [ Open_append; Open_creat ] 0o644
        (Global_paths.join paths.Global_paths.log "opencode.log")
    in
    output_string channel ("ERROR " ^ message ^ "\n");
    close_out channel
  with _ -> ()

(* Http_engine (sqrequest first, curl fallback), binary-safe body. *)
let http_fetch ~url ~headers =
  let curl_argv config =
    [ "curl"; "-q"; "-sS"; "-i"; "-L"; "--max-redirs"; "20"; "-K"; config;
      "--"; url ]
  in
  match
    Http_engine.request ~method_:"GET" ~url ~headers ~body:None
      ~redirects:20 ~curl_argv ()
  with
  | Error _ -> None
  | Ok collected -> (
      if Http_engine.exit_code collected.Http_engine.status <> 0 then None
      else
        match Http_engine.split_head collected.Http_engine.raw with
        | Some (status, _headers, body) -> Some (status, body)
        | None -> None)

(* retryTransient: 2 retries, exponential 200ms jittered, on transport
   errors and non-2xx responses (filterStatusOk). *)
let fetch_ok fetch ~url ~headers =
  let rec attempt retries_left delay =
    match fetch ~url ~headers with
    | Some (status, body) when status >= 200 && status < 300 -> Some body
    | _ ->
        if retries_left <= 0 then None
        else begin
          Unix.sleepf (delay *. (0.5 +. Random.float 1.0));
          attempt (retries_left - 1) (delay *. 2.0)
        end
  in
  attempt 2 0.2

let sha1_hex text =
  let digest = Digest.string text in
  let buffer = Buffer.create 40 in
  String.iter
    (fun c -> Buffer.add_string buffer (Printf.sprintf "%02x" (Char.code c)))
    digest;
  Buffer.contents buffer

let exists path = try Sys.file_exists path with Sys_error _ -> false

let read_file_opt path =
  try
    let channel = open_in_bin path in
    let text = really_input_string channel (in_channel_length channel) in
    close_in channel;
    Some text
  with Sys_error _ | End_of_file -> None

let write_file path body =
  Global_paths.mkdir_p (Filename.dirname path);
  let channel = open_out_bin path in
  output_string channel body;
  close_out channel

let rec remove_tree path =
  match (try Some (Unix.lstat path) with Unix.Unix_error _ -> None) with
  | None -> ()
  | Some info ->
      if info.Unix.st_kind = Unix.S_DIR then begin
        (match Sys.readdir path with
        | entries ->
            Array.iter
              (fun entry -> remove_tree (Global_paths.join path entry))
              entries
        | exception Sys_error _ -> ());
        try Unix.rmdir path with Unix.Unix_error _ -> ()
      end
      else try Unix.unlink path with Unix.Unix_error _ -> ()

(* URL origin (scheme://host[:port], lowercased scheme/host) for the
   cross-origin file check; None when the URL does not parse. *)
let origin url =
  match String.index_opt url ':' with
  | None -> None
  | Some colon ->
      let scheme = String.lowercase_ascii (String.sub url 0 colon) in
      let rest =
        String.sub url (colon + 1) (String.length url - colon - 1)
      in
      if String.length rest < 2 || String.sub rest 0 2 <> "//" then None
      else
        let authority = String.sub rest 2 (String.length rest - 2) in
        let stop =
          match
            List.filter_map
              (fun c -> String.index_opt authority c)
              [ '/'; '?'; '#' ]
          with
          | [] -> String.length authority
          | indices -> List.fold_left min (String.length authority) indices
        in
        let authority = String.sub authority 0 stop in
        (* strip userinfo *)
        let authority =
          match String.rindex_opt authority '@' with
          | Some at ->
              String.sub authority (at + 1) (String.length authority - at - 1)
          | None -> authority
        in
        if authority = "" then None
        else Some (scheme ^ "://" ^ String.lowercase_ascii authority)

let encode_uri_component value =
  let unreserved c =
    (c >= 'a' && c <= 'z')
    || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9')
    || c = '-' || c = '_' || c = '.' || c = '~'
    || c = '!' || c = '*' || c = '\'' || c = '(' || c = ')'
  in
  let buffer = Buffer.create (String.length value) in
  String.iter
    (fun c ->
      if unreserved c then Buffer.add_char buffer c
      else Buffer.add_string buffer (Printf.sprintf "%%%02X" (Char.code c)))
    value;
  Buffer.contents buffer

type index_skill = {
  name : string;
  version : string option;
  files : string list;
}

(* Schema decode: any type mismatch fails the whole index. *)
let decode_index body =
  match Json.parse body with
  | Error _ -> None
  | Ok json -> (
      match Option.bind (Json.find "skills" json) Json.as_array with
      | None -> None
      | Some items ->
          let decode item =
            match
              ( Option.bind (Json.find "name" item) Json.as_string,
                Json.find "version" item,
                Option.bind (Json.find "files" item) Json.as_array )
            with
            | Some name, version, Some files ->
                let version =
                  match version with
                  | None -> Some None
                  | Some value ->
                      Option.map (fun v -> Some v) (Json.as_string value)
                in
                let files =
                  List.fold_right
                    (fun file acc ->
                      match (Json.as_string file, acc) with
                      | Some file, Some acc -> Some (file :: acc)
                      | _ -> None)
                    files (Some [])
                in
                (match (version, files) with
                | Some version, Some files -> Some { name; version; files }
                | _ -> None)
            | _ -> None
          in
          List.fold_right
            (fun item acc ->
              match (decode item, acc) with
              | Some skill, Some acc -> Some (skill :: acc)
              | _ -> None)
            items (Some []))

let download fetch ~url ~destination =
  if exists destination then true
  else
    match fetch_ok fetch ~url ~headers:[] with
    | Some body -> (
        try
          write_file destination body;
          true
        with Sys_error _ | Unix.Unix_error _ ->
          log_error ("failed to download skill file url=" ^ url);
          false)
    | None ->
        log_error ("failed to download skill file url=" ^ url);
        false

let pull ?(fetch = http_fetch) ?cache url =
  let base =
    if url <> "" && url.[String.length url - 1] = '/' then url else url ^ "/"
  in
  match origin base with
  | None ->
      log_error ("failed to fetch skill index url=" ^ base ^ "index.json");
      []
  | Some base_origin -> (
      let index_url = base ^ "index.json" in
      let index =
        match
          fetch_ok fetch ~url:index_url
            ~headers:[ ("Accept", "application/json") ]
        with
        | Some body -> decode_index body
        | None -> None
      in
      match index with
      | None ->
          log_error ("failed to fetch skill index url=" ^ index_url);
          []
      | Some skills ->
          let cache =
            Option.value cache
              ~default:(Global_paths.current ()).Global_paths.cache
          in
          let source_root =
            Global_paths.join_all cache [ "skills"; sha1_hex base ]
          in
          List.concat_map
            (fun skill ->
              if not (Instructions.is_safe_segment skill.name) then []
              else if
                not
                  (List.mem "SKILL.md" skill.files
                  || List.mem (skill.name ^ ".md") skill.files)
              then []
              else
                let root = Global_paths.join source_root skill.name in
                let skill_url = base ^ encode_uri_component skill.name ^ "/" in
                (* Whole-skill validation before any file request. *)
                let files =
                  List.fold_right
                    (fun file acc ->
                      match acc with
                      | None -> None
                      | Some acc ->
                          if not (Instructions.is_safe_relative_path file)
                          then None
                          else
                            let resource = skill_url ^ file in
                            if origin resource <> Some base_origin then None
                            else
                              let destination =
                                List.fold_left Global_paths.join root
                                  (String.split_on_char '/' file)
                              in
                              if
                                destination = root
                                || not
                                     (Instructions.contains_directory root
                                        destination)
                              then None
                              else Some ((file, resource, destination) :: acc))
                    skill.files (Some [])
                in
                match files with
                | None -> []
                | Some files ->
                    let version_file =
                      Global_paths.join root ".opencode-version"
                    in
                    let current =
                      match skill.version with
                      | None -> None
                      | Some _ -> read_file_opt version_file
                    in
                    (match skill.version with
                    | None -> 
                        List.iter
                          (fun (_file, resource, destination) ->
                            ignore (download fetch ~url:resource ~destination))
                          files
                    | Some version when current = Some version ->
                        List.iter
                          (fun (_file, resource, destination) ->
                            ignore (download fetch ~url:resource ~destination))
                          files
                    | Some version ->
                        let token =
                          Printf.sprintf "%d-%d" (Unix.getpid ())
                            (Random.int 1_000_000_000)
                        in
                        let staging = root ^ ".tmp-" ^ token in
                        let backup = root ^ ".old-" ^ token in
                        (try
                           let downloaded =
                             List.map
                               (fun (file, resource, _destination) ->
                                 download fetch ~url:resource
                                   ~destination:
                                     (List.fold_left Global_paths.join staging
                                        (String.split_on_char '/' file)))
                               files
                           in
                           if
                             List.for_all (fun ok -> ok) downloaded
                             && (exists
                                   (Global_paths.join staging "SKILL.md")
                                || exists
                                     (Global_paths.join staging
                                        (skill.name ^ ".md")))
                           then begin
                             write_file
                               (Global_paths.join staging ".opencode-version")
                               version;
                             let cached = exists root in
                             if cached then Unix.rename root backup;
                             (try Unix.rename staging root
                              with Unix.Unix_error _ as error ->
                                if cached then
                                  (try Unix.rename backup root
                                   with Unix.Unix_error _ -> ());
                                raise error);
                             if cached then remove_tree backup
                           end
                         with Sys_error _ | Unix.Unix_error _ ->
                           log_error
                             ("failed to refresh skill skill=" ^ skill.name));
                        remove_tree staging);
                    if
                      exists (Global_paths.join root "SKILL.md")
                      || exists (Global_paths.join root (skill.name ^ ".md"))
                    then [ root ]
                    else [])
            skills)

(* Refresh state (config/plugin/skill.ts): a URL source that loaded
   completely is not re-pulled until the sources change; one that
   returned no directories (fetch failure or empty index) is marked
   incomplete and retried on the next load. Without this, every
   system-prompt assembly would re-GET index.json. *)
let pull_cache : (string, string list) Hashtbl.t = Hashtbl.create 8
let pull_mutex = Mutex.create ()

let pull_memoized url =
  Mutex.lock pull_mutex;
  Fun.protect
    ~finally:(fun () -> Mutex.unlock pull_mutex)
    (fun () ->
      match Hashtbl.find_opt pull_cache url with
      | Some directories -> directories
      | None ->
          let directories = pull url in
          if directories <> [] then Hashtbl.replace pull_cache url directories;
          directories)
