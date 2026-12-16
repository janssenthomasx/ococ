(* Formatter subsystem, mirroring opencode:
   - packages/core/src/formatter.ts (service, editor, command cache,
     first successful matching formatter wins)
   - packages/core/src/formatter/builtins.ts (built-in table and
     enabled probes, in order)
   - packages/core/src/config/plugin/formatter.ts (configured
     overrides over the built-ins)
   - packages/schema/src/config/formatter.ts (config shape, decoded
     in Config)

   A formatter only exists once configuration mentions [formatter]:
   [true] enables the built-ins, an object enables them plus the
   named overrides, [false] (or no mention at all) leaves the
   registry empty. *)

type info = {
  id : int;
  name : string;
  environment : (string * string) list;
  extensions : string list;
  (* [None] is the original's [false]: not enabled here. *)
  enabled : unit -> string list option;
}

let next_id = ref 0

let make_info ~name ?(environment = []) ~extensions ~enabled () =
  incr next_id;
  { id = !next_id; name; environment; extensions; enabled }

type editor = {
  set : info -> unit;
  remove : string -> unit;
}

type t = {
  directory : string;
  worktree : string;
  bin : string;
  cache_dir : string;
  getenv : string -> string option;
  npm_which : string -> string option;
  log : string -> unit;
  mutable formatters : info list;
  mutable transforms : (editor -> unit) list;
  mutable configured : Config.formatter_config option;
  (* WeakMap<Info, string[]> in the original: only successful
     resolutions are cached, keyed by the formatter object. *)
  commands : (int, string list) Hashtbl.t;
}

(* ---------- small filesystem / process helpers ---------- *)

let join = Global_paths.join

let contains text needle =
  let length = String.length text and size = String.length needle in
  let rec go index =
    index + size <= length
    && (String.sub text index size = needle || go (index + 1))
  in
  size = 0 || go 0

let exists path = try Sys.file_exists path with Sys_error _ -> false

let read_text path =
  try
    let channel = open_in_bin path in
    let buffer = Buffer.create 4096 in
    (try
       while true do
         Buffer.add_channel buffer channel 4096
       done
     with End_of_file -> ());
    close_in channel;
    Some (Buffer.contents buffer)
  with Sys_error _ -> None

let dirname path =
  let trimmed =
    let length = String.length path in
    if length > 1 && path.[length - 1] = '/' then
      String.sub path 0 (length - 1)
    else path
  in
  match String.rindex_opt trimmed '/' with
  | None -> "."
  | Some 0 -> "/"
  | Some index -> String.sub trimmed 0 index

(* FSUtil.up: check [start], then each parent, stopping after the
   [stop] directory itself has been checked. *)
let find_up ~start ~stop target =
  let rec go current acc =
    let candidate = join current target in
    let acc = if exists candidate then candidate :: acc else acc in
    if current = stop then List.rev acc
    else
      let parent = dirname current in
      if parent = current then List.rev acc else go parent acc
  in
  go start []

let is_executable path =
  try
    let stat = Unix.stat path in
    stat.Unix.st_kind <> Unix.S_DIR
    &&
    (try
       Unix.access path [ Unix.X_OK ];
       true
     with Unix.Unix_error _ -> false)
  with Unix.Unix_error _ -> false

(* core/src/util/which.ts: PATH with the global bin directory
   appended. *)
let which ~getenv ~bin command =
  if String.contains command '/' then
    if is_executable command then Some command else None
  else
    let base = Option.value (getenv "PATH") ~default:"" in
    let search =
      if base <> "" && bin <> "" then base ^ ":" ^ bin
      else if base <> "" then base
      else bin
    in
    String.split_on_char ':' search
    |> List.find_map (fun directory ->
           let directory = if directory = "" then "." else directory in
           let candidate = join directory command in
           if is_executable candidate then Some candidate else None)

let environment_array ~getenv overrides =
  let base =
    Unix.environment () |> Array.to_list
    |> List.filter_map (fun entry ->
           match String.index_opt entry '=' with
           | Some index ->
               Some
                 ( String.sub entry 0 index,
                   String.sub entry (index + 1)
                     (String.length entry - index - 1) )
           | None -> None)
  in
  (* [getenv] is the process environment in production; tests inject
     PATH through it, so let it win for the keys it defines. *)
  let base =
    List.fold_left
      (fun acc (key, _) ->
        match getenv key with
        | Some value -> (key, value) :: List.remove_assoc key acc
        | None -> acc)
      base base
  in
  let merged =
    List.fold_left
      (fun acc (key, value) -> (key, value) :: List.remove_assoc key acc)
      base overrides
  in
  Array.of_list
    (List.map (fun (key, value) -> key ^ "=" ^ value) merged)

(* AppProcess.run with stdin/stdout/stderr ignored, in the location
   directory (pint's ./vendor/bin/pint is relative to it). [None] is
   a spawn failure, which the original logs and skips. *)
let run_in ~getenv ~cwd ~environment command =
  match command with
  | [] -> None
  | program :: _ -> (
      try
        let devnull = Unix.openfile "/dev/null" [ Unix.O_RDWR ] 0o666 in
        match Unix.fork () with
        | 0 ->
            (try
               Unix.chdir cwd;
               Unix.dup2 devnull Unix.stdin;
               Unix.dup2 devnull Unix.stdout;
               Unix.dup2 devnull Unix.stderr;
               Unix.execvpe program (Array.of_list command)
                 (environment_array ~getenv environment)
             with _ -> ());
            Unix._exit 127
        | pid ->
            Unix.close devnull;
            Some (snd (Unix.waitpid [] pid))
      with Unix.Unix_error _ -> None)

let run_capture ~getenv ~cwd command =
  match command with
  | [] -> None
  | program :: _ -> (
      try
        let read_end, write_end = Unix.pipe () in
        match Unix.fork () with
        | 0 ->
            (try
               Unix.chdir cwd;
               let devnull =
                 Unix.openfile "/dev/null" [ Unix.O_RDONLY ] 0o666
               in
               Unix.dup2 devnull Unix.stdin;
               Unix.dup2 write_end Unix.stdout;
               Unix.dup2 write_end Unix.stderr;
               Unix.close read_end;
               Unix.close write_end;
               Unix.execvpe program (Array.of_list command)
                 (environment_array ~getenv [])
             with _ -> ());
            Unix._exit 127
        | pid ->
            Unix.close write_end;
            let buffer = Buffer.create 4096 in
            let chunk = Bytes.create 4096 in
            let rec drain () =
              match Unix.read read_end chunk 0 4096 with
              | 0 -> ()
              | count ->
                  Buffer.add_subbytes buffer chunk 0 count;
                  drain ()
              | exception Unix.Unix_error (Unix.EINTR, _, _) -> drain ()
            in
            drain ();
            Unix.close read_end;
            let _, status = Unix.waitpid [] pid in
            Some (status, Buffer.contents buffer)
      with Unix.Unix_error _ -> None)

let exit_code = function
  | Unix.WEXITED code -> Some code
  | Unix.WSIGNALED _ | Unix.WSTOPPED _ -> None

(* ---------- Npm.which (util/npm.ts) ---------- *)

let npm_cache_key package =
  (* Bare registry names install as name@latest. *)
  package ^ "@latest"

let npm_pick ~cache_dir package directory =
  let bin_dir = join (join directory "node_modules") ".bin" in
  let files =
    try Sys.readdir bin_dir |> Array.to_list with Sys_error _ -> []
  in
  match files with
  | [] -> None
  | [ only ] -> Some (join bin_dir only)
  | _ -> (
      let manifest =
        join
          (join (join directory "node_modules") package)
          "package.json"
      in
      let parsed =
        Option.bind (read_text manifest) (fun text ->
            match Json.parse text with Ok value -> Some value | Error _ -> None)
      in
      let unscoped =
        if String.length package > 0 && package.[0] = '@' then
          match String.index_opt package '/' with
          | Some index ->
              String.sub package (index + 1)
                (String.length package - index - 1)
          | None -> package
        else package
      in
      match Option.bind parsed (Json.find "bin") with
      | Some (Json.String _) -> Some (join bin_dir unscoped)
      | Some (Json.Object fields) ->
          let selected =
            if List.mem_assoc unscoped fields then Some unscoped
            else match fields with (key, _) :: _ -> Some key | [] -> None
          in
          Option.map (join bin_dir) selected
      | _ ->
          ignore cache_dir;
          Some (join bin_dir (List.hd files)))

let npm_which_default ~cache_dir ~getenv ~bin package =
  let root = join (join cache_dir "npm") (npm_cache_key package) in
  let generation () =
    try
      Sys.readdir root |> Array.to_list
      |> List.filter_map int_of_string_opt
      |> List.sort compare |> List.rev
      |> (function latest :: _ -> Some (join root (string_of_int latest)) | [] -> None)
    with Sys_error _ -> None
  in
  let pick () =
    match generation () with
    | Some directory -> npm_pick ~cache_dir package directory
    | None -> None
  in
  match pick () with
  | Some _ as found -> found
  | None -> (
      (* Npm.which installs on a miss (Arborist in the original; the
         npm CLI into the same cache layout here). *)
      match which ~getenv ~bin "npm" with
      | None -> None
      | Some npm ->
          let directory =
            match generation () with
            | Some directory -> directory
            | None -> join root "1"
          in
          Tool_edit.mkdir_p directory;
          let manifest = join directory "package.json" in
          if not (exists manifest) then begin
            let channel = open_out_bin manifest in
            output_string channel "{\"private\":true}\n";
            close_out channel
          end;
          (match
             run_capture ~getenv ~cwd:directory
               [
                 npm;
                 "install";
                 "--prefix";
                 directory;
                 "--ignore-scripts";
                 "--no-audit";
                 "--no-fund";
                 "--save-exact";
                 package;
               ]
           with
           | Some (Unix.WEXITED 0, _) -> pick ()
           | _ -> None))

(* ---------- built-ins (formatter/builtins.ts) ---------- *)

let web_extensions =
  [
    ".js"; ".jsx"; ".mjs"; ".cjs"; ".ts"; ".tsx"; ".mts"; ".cts"; ".html";
    ".htm"; ".css"; ".scss"; ".sass"; ".less"; ".vue"; ".svelte"; ".json";
    ".jsonc"; ".yaml"; ".yml"; ".toml"; ".xml"; ".md"; ".mdx"; ".graphql";
    ".gql";
  ]

let has_record_key value field key =
  match Json.find field value with
  | Some (Json.Object fields) -> List.mem_assoc key fields
  | _ -> false

let has_dependency value dependency =
  has_record_key value "dependencies" dependency
  || has_record_key value "devDependencies" dependency

let builtins service =
  let directory = service.directory in
  let find_executable = which ~getenv:service.getenv ~bin:service.bin in
  let find_up = find_up ~start:directory ~stop:service.worktree in
  let read_json path =
    match read_text path with
    | Some text -> (
        match Json.parse text with
        | Ok value -> value
        | Error _ -> raise Not_found)
    | None -> raise Not_found
  in
  let read_text_or_empty path = Option.value (read_text path) ~default:"" in
  let command_output command =
    run_capture ~getenv:service.getenv ~cwd:directory command
  in
  let executable name extensions args =
    make_info ~name ~extensions
      ~enabled:(fun () ->
        Option.map (fun found -> found :: args) (find_executable name))
      ()
  in
  let guarded enabled () = try enabled () with _ -> None in
  let bun_environment = [ ("BUN_BE_BUN", "1") ] in
  let gofmt = executable "gofmt" [ ".go" ] [ "-w"; "$FILE" ] in
  let mix =
    executable "mix"
      [ ".ex"; ".exs"; ".eex"; ".heex"; ".leex"; ".neex"; ".sface" ]
      [ "format"; "$FILE" ]
  in
  let npm_dependency name package extensions args =
    make_info ~name ~environment:bun_environment ~extensions
      ~enabled:
        (guarded (fun () ->
             find_up "package.json"
             |> List.find_map (fun file ->
                    if not (has_dependency (read_json file) package) then None
                    else
                      Option.map
                        (fun found -> found :: args)
                        (service.npm_which package))))
      ()
  in
  let prettier =
    npm_dependency "prettier" "prettier" web_extensions [ "--write"; "$FILE" ]
  in
  let oxfmt =
    npm_dependency "oxfmt" "oxfmt"
      [ ".js"; ".jsx"; ".mjs"; ".cjs"; ".ts"; ".tsx"; ".mts"; ".cts" ]
      [ "$FILE" ]
  in
  let biome =
    make_info ~name:"biome" ~environment:bun_environment
      ~extensions:web_extensions
      ~enabled:
        (guarded (fun () ->
             let found =
               List.concat_map find_up [ "biome.json"; "biome.jsonc" ]
             in
             if found = [] then None
             else
               Option.map
                 (fun found -> found :: [ "format"; "--write"; "$FILE" ])
                 (service.npm_which "@biomejs/biome")))
      ()
  in
  let zig = executable "zig" [ ".zig"; ".zon" ] [ "fmt"; "$FILE" ] in
  let clang =
    make_info ~name:"clang-format"
      ~extensions:
        [
          ".c"; ".cc"; ".cpp"; ".cxx"; ".c++"; ".h"; ".hh"; ".hpp"; ".hxx";
          ".h++"; ".ino"; ".C"; ".H";
        ]
      ~enabled:
        (guarded (fun () ->
             if find_up ".clang-format" = [] then None
             else
               Option.map
                 (fun found -> [ found; "-i"; "$FILE" ])
                 (find_executable "clang-format")))
      ()
  in
  let ktlint = executable "ktlint" [ ".kt"; ".kts" ] [ "-F"; "$FILE" ] in
  let ruff =
    make_info ~name:"ruff" ~extensions:[ ".py"; ".pyi" ]
      ~enabled:
        (guarded (fun () ->
             match find_executable "ruff" with
             | None -> None
             | Some found ->
                 let config_match =
                   List.exists
                     (fun config ->
                       match find_up config with
                       | [] -> false
                       | first :: _ ->
                           config <> "pyproject.toml"
                           || contains
                                (read_text_or_empty first) "[tool.ruff]")
                     [ "pyproject.toml"; "ruff.toml"; ".ruff.toml" ]
                 in
                 let dependency_match =
                   List.exists
                     (fun dependency ->
                       match find_up dependency with
                       | [] -> false
                       | first :: _ ->
                           contains (read_text_or_empty first) "ruff")
                     [ "requirements.txt"; "pyproject.toml"; "Pipfile" ]
                 in
                 if config_match || dependency_match then
                   Some [ found; "format"; "$FILE" ]
                 else None))
      ()
  in
  let air =
    make_info ~name:"air" ~extensions:[ ".R" ]
      ~enabled:(fun () ->
        match find_executable "air" with
        | None -> None
        | Some found -> (
            match command_output [ found; "--help" ] with
            | Some (Unix.WEXITED 0, output) ->
                let first =
                  match String.split_on_char '\n' output with
                  | first :: _ -> first
                  | [] -> ""
                in
                if
                  contains first "R language"
                  && contains first "formatter"
                then Some [ found; "format"; "$FILE" ]
                else None
            | _ -> None))
      ()
  in
  let uv =
    make_info ~name:"uv" ~extensions:[ ".py"; ".pyi" ]
      ~enabled:(fun () ->
        match find_executable "uv" with
        | None -> None
        | Some found -> (
            match command_output [ found; "format"; "--help" ] with
            | Some (Unix.WEXITED 0, _) ->
                Some [ found; "format"; "--"; "$FILE" ]
            | _ -> None))
      ()
  in
  let rubocop =
    executable "rubocop"
      [ ".rb"; ".rake"; ".gemspec"; ".ru" ]
      [ "--autocorrect"; "$FILE" ]
  in
  let standardrb =
    executable "standardrb"
      [ ".rb"; ".rake"; ".gemspec"; ".ru" ]
      [ "--fix"; "$FILE" ]
  in
  let htmlbeautifier =
    executable "htmlbeautifier" [ ".erb"; ".html.erb" ] [ "$FILE" ]
  in
  let dart = executable "dart" [ ".dart" ] [ "format"; "$FILE" ] in
  let ocamlformat =
    make_info ~name:"ocamlformat" ~extensions:[ ".ml"; ".mli" ]
      ~enabled:
        (guarded (fun () ->
             if find_up ".ocamlformat" = [] then None
             else
               Option.map
                 (fun found -> [ found; "-i"; "$FILE" ])
                 (find_executable "ocamlformat")))
      ()
  in
  let terraform =
    executable "terraform" [ ".tf"; ".tfvars" ] [ "fmt"; "$FILE" ]
  in
  let latexindent =
    executable "latexindent" [ ".tex" ] [ "-w"; "-s"; "$FILE" ]
  in
  let gleam = executable "gleam" [ ".gleam" ] [ "format"; "$FILE" ] in
  let shfmt = executable "shfmt" [ ".sh"; ".bash" ] [ "-w"; "$FILE" ] in
  let nixfmt = executable "nixfmt" [ ".nix" ] [ "$FILE" ] in
  let rustfmt = executable "rustfmt" [ ".rs" ] [ "$FILE" ] in
  let pint =
    make_info ~name:"pint" ~extensions:[ ".php" ]
      ~enabled:
        (guarded (fun () ->
             find_up "composer.json"
             |> List.find_map (fun file ->
                    let json = read_json file in
                    if
                      has_record_key json "require" "laravel/pint"
                      || has_record_key json "require-dev" "laravel/pint"
                    then Some [ "./vendor/bin/pint"; "$FILE" ]
                    else None)))
      ()
  in
  let ormolu = executable "ormolu" [ ".hs" ] [ "-i"; "$FILE" ] in
  let cljfmt =
    executable "cljfmt"
      [ ".clj"; ".cljs"; ".cljc"; ".edn" ]
      [ "fix"; "--quiet"; "$FILE" ]
  in
  let dfmt = executable "dfmt" [ ".d" ] [ "-i"; "$FILE" ] in
  [
    gofmt; mix; oxfmt; prettier; biome; zig; clang; ktlint; ruff; air; uv;
    rubocop; standardrb; htmlbeautifier; dart; ocamlformat; terraform;
    latexindent; gleam; shfmt; nixfmt; rustfmt; pint; ormolu; cljfmt; dfmt;
  ]

(* ---------- service (formatter.ts + config plugin) ---------- *)

let editor_of service =
  {
    set =
      (fun formatter ->
        if
          List.exists
            (fun (item : info) -> item.name = formatter.name)
            service.formatters
        then
          service.formatters <-
            List.map
              (fun (item : info) ->
                if item.name = formatter.name then formatter else item)
              service.formatters
        else service.formatters <- service.formatters @ [ formatter ]);
    remove =
      (fun name ->
        service.formatters <-
          List.filter
            (fun (item : info) -> item.name <> name)
            service.formatters);
  }

let apply_configured service editor =
  match service.configured with
  | None | Some (Config.Formatter_bool false) -> ()
  | Some (Config.Formatter_bool true) ->
      List.iter editor.set (builtins service)
  | Some (Config.Formatter_entries configured) ->
      let built_ins = builtins service in
      List.iter editor.set built_ins;
      List.iter
        (fun (name, (entry : Config.formatter_entry)) ->
          if entry.disabled = Some true then editor.remove name
          else
            let built_in =
              List.find_opt (fun (item : info) -> item.name = name) built_ins
            in
            let extensions =
              match entry.extensions with
              | Some extensions -> extensions
              | None -> (
                  match built_in with
                  | Some built_in -> built_in.extensions
                  | None -> [])
            in
            let environment =
              let base =
                match built_in with
                | Some built_in -> built_in.environment
                | None -> []
              in
              List.fold_left
                (fun acc (key, value) ->
                  (key, value) :: List.remove_assoc key acc)
                base
                (Option.value entry.environment ~default:[])
              |> List.rev
            in
            let enabled =
              match (built_in, entry.command) with
              | Some built_in, None -> built_in.enabled
              | _, Some command -> fun () -> Some command
              | _, None -> fun () -> None
            in
            editor.set
              (make_info ~name ~environment ~extensions ~enabled ()))
        configured

let reload service =
  service.formatters <- [];
  Hashtbl.clear service.commands;
  let editor = editor_of service in
  apply_configured service editor;
  List.iter (fun transform -> transform editor) service.transforms

let create ~directory ?worktree ?bin ?cache_dir
    ?(getenv = Sys.getenv_opt) ?npm_which ?(log = fun _ -> ())
    ?configured () =
  let paths = Global_paths.current () in
  let bin = Option.value bin ~default:paths.bin in
  let cache_dir = Option.value cache_dir ~default:paths.cache in
  let service =
    {
      directory;
      worktree = Option.value worktree ~default:directory;
      bin;
      cache_dir;
      getenv;
      npm_which =
        Option.value npm_which
          ~default:(npm_which_default ~cache_dir ~getenv ~bin);
      log;
      formatters = [];
      transforms = [];
      configured;
      commands = Hashtbl.create 16;
    }
  in
  reload service;
  service

let of_config ~directory ?worktree (config : Config.t) =
  create ~directory ?worktree ?configured:config.formatter ()

(* ConfigEntryObserver reload: replace the configured selection and
   rebuild, clearing resolved commands. *)
let set_configured service configured =
  service.configured <- configured;
  reload service

let transform service callback =
  service.transforms <- service.transforms @ [ callback ];
  callback (editor_of service)

let formatters service = service.formatters

let command service (formatter : info) =
  match Hashtbl.find_opt service.commands formatter.id with
  | Some cached -> Some cached
  | None -> (
      match formatter.enabled () with
      | Some resolved ->
          Hashtbl.replace service.commands formatter.id resolved;
          Some resolved
      | None -> None)

(* Node path.extname *)
let extension filepath =
  let base =
    match String.rindex_opt filepath '/' with
    | Some index ->
        String.sub filepath (index + 1) (String.length filepath - index - 1)
    | None -> filepath
  in
  match String.rindex_opt base '.' with
  | None | Some 0 -> ""
  | Some index -> String.sub base index (String.length base - index)

let replace_first text ~from ~to_ =
  let length = String.length text and needle = String.length from in
  let rec go index =
    if index + needle > length then text
    else if String.sub text index needle = from then
      String.sub text 0 index ^ to_
      ^ String.sub text (index + needle) (length - index - needle)
    else go (index + 1)
  in
  if needle = 0 then text else go 0

(* Formatter.file: local targets only; matching formatters in
   registry order; the first exit-0 wins, failures fall through. *)
let file service ?(local = true) filepath =
  if not local then false
  else
    let extension = extension filepath in
    let matching =
      List.filter
        (fun (formatter : info) -> List.mem extension formatter.extensions)
        service.formatters
    in
    List.exists
      (fun (formatter : info) ->
        match command service formatter with
        | None -> false
        | Some enabled ->
            let cmd =
              List.map
                (fun argument ->
                  replace_first argument ~from:"$FILE" ~to_:filepath)
                enabled
            in
            service.log
              (Printf.sprintf "formatting file %s: %s" filepath
                 (String.concat " " cmd));
            (match
               run_in ~getenv:service.getenv ~cwd:service.directory
                 ~environment:formatter.environment cmd
             with
             | None ->
                 service.log
                   (Printf.sprintf "failed to format file %s: %s" filepath
                      (String.concat " " cmd));
                 false
             | Some status -> (
                 match exit_code status with
                 | Some 0 -> true
                 | Some code ->
                     service.log
                       (Printf.sprintf
                          "formatter exited unsuccessfully %s: %s (%d)"
                          filepath (String.concat " " cmd) code);
                     false
                 | None -> false)))
      matching
