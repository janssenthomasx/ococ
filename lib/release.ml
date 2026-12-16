(* Release packaging / install / upgrade-channel shapes, aligned with
   the original (read as plain text only): the root [install] script,
   packages/script/src/index.ts (channel/version), packages/cli
   script/pack.ts (npm tarballs, wrapper package, standalone
   archives), script/release.ts (version input), and
   packages/cli/src/services/updater.ts (channel sanitize + release
   lookup URL). Pure decisions only: no publishing, no downloads. *)

let starts_with s prefix =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let ends_with s suffix =
  String.length s >= String.length suffix
  && String.sub s (String.length s - String.length suffix)
       (String.length suffix)
     = suffix

let trim = String.trim

(* ---------- channel / version (packages/script/src/index.ts) ---------- *)

(* [^a-zA-Z0-9._-] -> "-" *)
let sanitize_channel channel =
  String.map
    (fun c ->
      if
        (c >= 'a' && c <= 'z')
        || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9')
        || c = '.' || c = '_' || c = '-'
      then c
      else '-')
    channel

let is_alnum c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')

(* CHANNEL: explicit env wins; a non-preview OPENCODE_VERSION means
   "latest"; otherwise the git branch (sanitized, "branch-" prefixed
   when it does not start alphanumeric); detached HEAD -> "detached". *)
let channel_of ~env_channel ~env_version ~branch =
  match env_channel with
  | Some channel when channel <> "" -> channel
  | _ -> (
      match env_version with
      | Some version when version <> "" && not (starts_with version "0.0.0-") ->
          "latest"
      | _ ->
          let branch = trim branch in
          if branch = "" then "detached"
          else
            let channel = sanitize_channel branch in
            if channel <> "" && is_alnum channel.[0] then channel
            else "branch-" ^ channel)

let is_preview channel = channel <> "latest"

(* previewBuildNumber: GITHUB_RUN_NUMBER (+ ".attempt" when > 1),
   else the UTC timestamp YYYYMMDDHHMM. [now_iso] is the ISO string
   whose first 16 chars have [-:T] stripped, as in the original. *)
let preview_build_number ~run_number ~run_attempt ~now_iso =
  match run_number with
  | Some run when run <> "" -> (
      match run_attempt with
      | Some attempt when attempt <> "" && attempt <> "1" ->
          run ^ "." ^ attempt
      | _ -> run)
  | _ ->
      let head =
        if String.length now_iso >= 16 then String.sub now_iso 0 16 else now_iso
      in
      String.concat ""
        (List.filter_map
           (fun c -> if c = '-' || c = ':' || c = 'T' then None else Some (String.make 1 c))
           (List.init (String.length head) (String.get head)))

(* VERSION: explicit env wins; latest-channel builds require it;
   preview builds are 0.0.0-<channel>-<build>. *)
let version_of ~env_version ~channel ~build_number =
  match env_version with
  | Some version when version <> "" -> Ok version
  | _ ->
      if not (is_preview channel) then
        Error "OPENCODE_VERSION is required for latest-channel builds"
      else Ok (Printf.sprintf "0.0.0-%s-%s" channel build_number)

(* script/release.ts version input: major|minor|patch, or an explicit
   semver ^\d+\.\d+\.\d+(?:[-.][0-9A-Za-z.-]+)?$ (default "patch"). *)
type release_input = Bump of string | Explicit of string

let is_digits s =
  s <> "" && String.for_all (fun c -> c >= '0' && c <= '9') s

let release_input_of input =
  match input with
  | "major" | "minor" | "patch" -> Some (Bump input)
  | _ ->
      let core, rest =
        match String.index_opt input '-' with
        | Some i ->
            ( String.sub input 0 i,
              Some (String.sub input i (String.length input - i)) )
        | None -> (input, None)
      in
      let core_ok =
        match String.split_on_char '.' core with
        | [ a; b; c ] -> is_digits a && is_digits b && is_digits c
        | _ -> false
      in
      let rest_ok =
        match rest with
        | None -> true
        | Some r ->
            String.length r > 1
            && String.for_all
                 (fun c -> is_alnum c || c = '.' || c = '-')
                 (String.sub r 1 (String.length r - 1))
      in
      (* the original also allows a dot-suffix: 1.2.3.beta *)
      let dotted_ok =
        match String.split_on_char '.' input with
        | a :: b :: c :: (_ :: _ as tail) ->
            is_digits a && is_digits b && is_digits c
            && List.for_all
                 (fun part ->
                   part <> ""
                   && String.for_all (fun ch -> is_alnum ch || ch = '-') part)
                 tail
        | _ -> false
      in
      if (core_ok && rest_ok) || dotted_ok then Some (Explicit input) else None

(* ---------- upgrade channel (services/updater.ts) ---------- *)

let encode_uri_component s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      if
        is_alnum c || c = '-' || c = '_' || c = '.' || c = '!' || c = '~'
        || c = '*' || c = '\'' || c = '(' || c = ')'
      then Buffer.add_char buf c
      else Buffer.add_string buf (Printf.sprintf "%%%02X" (Char.code c)))
    s;
  Buffer.contents buf

(* release(): brew-core reads formulae.brew.sh; everything else hits
   https://opencode.ai/update/api/<channel>/<artifact>/<distribution>
   ?current=<version> with the sanitized channel, distribution
   "homebrew" for brew and "npm" otherwise. *)
let update_url ~channel ~artifact ~current ~brew ~brew_core =
  if brew_core then "https://formulae.brew.sh/api/formula/opencode.json"
  else
    Printf.sprintf "https://opencode.ai/update/api/%s/%s/%s?current=%s"
      (encode_uri_component (sanitize_channel channel))
      (encode_uri_component artifact)
      (if brew then "homebrew" else "npm")
      (encode_uri_component current)

(* The install script's version discovery endpoint (latest channel,
   cli artifact, npm distribution, no current). *)
let latest_metadata_url = "https://opencode.ai/update/api/latest/cli/npm"

(* ---------- install target detection (root install script) ---------- *)

type probe = {
  uname_s : string;
  uname_m : string;
  rosetta : bool; (* sysctl sysctl.proc_translated = 1 *)
  processor_identifier : string;
  avx2 : bool;
  cpu_flags : string; (* linux /proc/cpuinfo flags line *)
  darwin_avx1 : string option; (* sysctl hw.optional.avx1_0 *)
  alpine : bool;
  ldd_musl : bool;
}

let os_of_uname uname_s =
  let lower = String.lowercase_ascii uname_s in
  if starts_with uname_s "Darwin" then "darwin"
  else if starts_with uname_s "Linux" then "linux"
  else if
    starts_with uname_s "MINGW" || starts_with uname_s "MSYS"
    || starts_with uname_s "CYGWIN"
  then "windows"
  else lower

let arch_of_uname uname_m =
  match uname_m with "aarch64" -> "arm64" | "x86_64" -> "x64" | other -> other

let supported_combos =
  [ "linux-x64"; "linux-arm64"; "darwin-x64"; "darwin-arm64"; "windows-x64";
    "windows-arm64" ]

(* Bun cannot start without SSE4.2/POPCNT (linux) or AVX (darwin);
   the installer refuses those CPUs. Returns the missing-feature
   description the original prints. *)
let missing_cpu ~os ~arch probe =
  if arch <> "x64" then None
  else if os = "linux" then
    let flags = String.split_on_char ' ' probe.cpu_flags in
    if
      probe.cpu_flags <> ""
      && (not (List.mem "sse4_2" flags) || not (List.mem "popcnt" flags))
    then Some "SSE4.2 and POPCNT (Intel Nehalem, AMD Bulldozer or newer)"
    else None
  else if os = "darwin" && probe.darwin_avx1 = Some "0" then
    Some "AVX (Intel Sandy Bridge or newer)"
  else None

type target_result =
  | Target of string
  | Unsupported of string (* "Unsupported OS/Arch: <os>/<arch>" *)
  | Unsupported_cpu of string

let target_of_probe probe =
  let os = os_of_uname probe.uname_s in
  let arch = arch_of_uname probe.uname_m in
  let arch =
    if os = "darwin" && arch = "x64" && probe.rosetta then "arm64" else arch
  in
  (* Git Bash/MSYS2 report x86_64 under emulation on Windows ARM64;
     the host CPU shows in the uname -s suffix / PROCESSOR_IDENTIFIER. *)
  let arch =
    if
      os = "windows" && arch = "x64"
      && (ends_with probe.uname_s "-ARM64"
         || starts_with probe.processor_identifier "ARM")
    then "arm64"
    else arch
  in
  if not (List.mem (os ^ "-" ^ arch) supported_combos) then
    Unsupported (Printf.sprintf "Unsupported OS/Arch: %s/%s" os arch)
  else
    match missing_cpu ~os ~arch probe with
    | Some missing -> Unsupported_cpu missing
    | None ->
        let is_musl = os = "linux" && (probe.alpine || probe.ldd_musl) in
        let needs_baseline = arch = "x64" && not probe.avx2 in
        let target = os ^ "-" ^ arch in
        let target = if needs_baseline then target ^ "-baseline" else target in
        let target = if is_musl then target ^ "-musl" else target in
        Target target

(* ---------- npm registry / package naming (install script) ---------- *)

let default_npm_registry = "https://registry.npmjs.org"

(* resolve_npm_registry: NPM_CONFIG_REGISTRY / npm_config_registry,
   trailing slashes stripped, only http(s) honored. *)
let resolve_npm_registry configured =
  let rec strip s =
    if ends_with s "/" then strip (String.sub s 0 (String.length s - 1)) else s
  in
  match configured with
  | None -> (default_npm_registry, None)
  | Some raw ->
      let configured = strip raw in
      if starts_with configured "http://" || starts_with configured "https://"
      then (configured, None)
      else if configured = "" then (default_npm_registry, None)
      else
        ( default_npm_registry,
          Some
            (Printf.sprintf "Warning: Ignoring invalid npm registry '%s'"
               configured) )

(* Latest metadata carries {version, package}; the package scope is
   the package name minus the trailing "/cli". *)
let parse_latest_metadata text =
  let field name =
    let needle = "\"" ^ name ^ "\":\"" in
    match
      let rec find i =
        if i + String.length needle > String.length text then None
        else if String.sub text i (String.length needle) = needle then
          Some (i + String.length needle)
        else find (i + 1)
      in
      find 0
    with
    | None -> None
    | Some start -> (
        match String.index_from_opt text start '"' with
        | Some stop -> Some (String.sub text start (stop - start))
        | None -> None)
  in
  match (field "version", field "package") with
  | Some version, Some package when version <> "" && package <> "" ->
      let scope =
        if ends_with package "/cli" then
          String.sub package 0 (String.length package - 4)
        else package
      in
      Some (version, scope)
  | _ -> None

let package_name ~scope ~target = scope ^ "/cli-" ^ target

(* Older clients install the minimum release before they can migrate
   package names: a 404 on a requested version retries the legacy
   @opencode-ai scope. *)
let legacy_package_name ~target = "@opencode-ai/cli-" ^ target

let tarball_filename ~target ~version =
  Printf.sprintf "cli-%s-%s.tgz" target version

let tarball_url ~registry ~package_name ~target ~version =
  Printf.sprintf "%s/%s/-/%s" registry package_name
    (tarball_filename ~target ~version)

(* Registry existence probe: the scope slash is %2f-encoded. *)
let registry_probe_url ~registry ~package_name ~version =
  let encoded =
    match String.index_opt package_name '/' with
    | Some i ->
        String.sub package_name 0 i ^ "%2f"
        ^ String.sub package_name (i + 1)
            (String.length package_name - i - 1)
    | None -> package_name
  in
  Printf.sprintf "%s/%s/%s" registry encoded version

let version_unavailable_message ~version ~target ~package_name =
  Printf.sprintf
    "Error: Version %s is not available for %s\n\
     Available versions: https://www.npmjs.com/package/%s?activeTab=versions"
    version target package_name

(* ---------- pack shapes (packages/cli/script/pack.ts) ---------- *)

(* Wrapper package.json (@opencode/cli): bin opencode + opencode2
   legacy command pointing at the same .exe placeholder replaced by
   postinstall, os/cpu, optionalDependencies = binary packages. *)
let wrapper_package_json ~name ~command ~legacy_command ~binary ~version
    ~license ~binaries =
  let bin_fields =
    [ (command, Json.String ("./bin/" ^ command ^ ".exe")) ]
    @ (match legacy_command with
      | Some legacy -> [ (legacy, Json.String ("./bin/" ^ command ^ ".exe")) ]
      | None -> [])
  in
  Json.Object
    ([ ("name", Json.String name); ("bin", Json.Object bin_fields) ]
    @ (if command <> binary then
         [ ("opencodeSourceBinary", Json.String binary) ]
       else [])
    @ [
        ( "scripts",
          Json.Object [ ("postinstall", Json.String "node ./postinstall.mjs") ]
        );
        ("version", Json.String version);
        ("license", Json.String license);
        ( "repository",
          Json.Object
            [
              ("type", Json.String "git");
              ( "url",
                Json.String "git+https://github.com/anomalyco/opencode.git" );
            ] );
        ( "os",
          Json.Array
            [ Json.String "darwin"; Json.String "linux"; Json.String "win32" ]
        );
        ("cpu", Json.Array [ Json.String "arm64"; Json.String "x64" ]);
        ( "optionalDependencies",
          Json.Object
            (List.map (fun (pkg, ver) -> (pkg, Json.String ver)) binaries) );
      ])

(* Binary package.json (@opencode/cli-<target>). *)
let binary_package_json ~target ~version ~license =
  let executable =
    if starts_with target "windows-" then "opencode.exe" else "opencode"
  in
  Json.Object
    [
      ("name", Json.String ("@opencode/cli-" ^ target));
      ("version", Json.String version);
      ("license", Json.String license);
      ( "bin",
        Json.Object [ ("opencode", Json.String ("./bin/" ^ executable)) ] );
      ("files", Json.Array [ Json.String "bin" ]);
    ]

(* pack() tarball name: pkg.name without @, slash -> dash. *)
let pack_tarball_name ~name ~version =
  let stripped =
    if starts_with name "@" then String.sub name 1 (String.length name - 1)
    else name
  in
  let dashed =
    String.map (fun c -> if c = '/' then '-' else c) stripped
  in
  Printf.sprintf "%s-%s.tgz" dashed version

(* Standalone archive: linux targets tar.gz, others zip;
   <binary>-<target>.<ext>. The main distribution archives linux
   only; the node distribution archives every target. *)
let archive_filename ~binary ~target =
  let extension = if starts_with target "linux-" then "tar.gz" else "zip" in
  Printf.sprintf "%s-%s.%s" binary target extension

let archives_target ~node_distribution ~target =
  node_distribution || starts_with target "linux-"

let node_targets =
  [ "darwin-arm64"; "linux-arm64"; "linux-x64"; "windows-arm64";
    "windows-x64" ]

(* packDistribution version agreement checks, verbatim errors. *)
let check_binary_versions ~name ~expected binaries =
  let versions = List.sort_uniq String.compare (List.map snd binaries) in
  match versions with
  | [] -> Error (Printf.sprintf "No binary packages found for %s" name)
  | [ version ] ->
      if version = expected then Ok version
      else
        Error
          (Printf.sprintf "Expected %s, got %s for %s" expected version name)
  | _ ->
      Error (Printf.sprintf "Binary package versions do not match for %s" name)

(* ---------- install layout (install script) ---------- *)

let install_dir home = home ^ "/.opencode/bin"

let installed_binary_name ~os = if os = "windows" then "opencode.exe" else "opencode"

let legacy_shim_name ~os =
  if os = "windows" then "opencode2.cmd" else "opencode2"

let legacy_shim_content ~os =
  if os = "windows" then
    "@echo off\n\"%~dp0opencode.exe\" %*\nexit /b %errorlevel%\n"
  else "#!/bin/sh\nexec \"$(dirname \"$0\")/opencode\" \"$@\"\n"

(* Shell config candidates per shell, in probe order. *)
let shell_config_files ~home ~xdg_config_home ~zdotdir ~shell =
  let zdotdir = match zdotdir with Some dir -> dir | None -> home in
  match shell with
  | "fish" -> [ home ^ "/.config/fish/config.fish" ]
  | "zsh" ->
      [
        zdotdir ^ "/.zshrc";
        zdotdir ^ "/.zshenv";
        xdg_config_home ^ "/zsh/.zshrc";
        xdg_config_home ^ "/zsh/.zshenv";
      ]
  | "bash" ->
      [
        home ^ "/.bashrc";
        home ^ "/.bash_profile";
        home ^ "/.profile";
        xdg_config_home ^ "/bash/.bashrc";
        xdg_config_home ^ "/bash/.bash_profile";
      ]
  | "ash" | "sh" -> [ home ^ "/.ashrc"; home ^ "/.profile"; "/etc/profile" ]
  | _ ->
      [
        home ^ "/.bashrc";
        home ^ "/.bash_profile";
        xdg_config_home ^ "/bash/.bashrc";
        xdg_config_home ^ "/bash/.bash_profile";
      ]

(* A new Mac has no ~/.zshrc: create the shell's main config. *)
let new_config_file ~home ~zdotdir ~shell =
  match shell with
  | "zsh" ->
      Some ((match zdotdir with Some dir -> dir | None -> home) ^ "/.zshrc")
  | "fish" -> Some (home ^ "/.config/fish/config.fish")
  | _ -> None

let path_command ~shell ~install_dir =
  match shell with
  | "fish" -> Some ("fish_add_path " ^ install_dir)
  | "zsh" | "bash" | "ash" | "sh" ->
      Some ("export PATH=" ^ install_dir ^ ":$PATH")
  | _ -> None
