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

(* ---------- cross-compile target matrix (cli script/build.ts) ---------- *)

(* allTargets, in original order. [os] keeps the original spelling
   ("win32"); target names map it to "windows". *)
type build_target = {
  os : string;
  arch : string; (* "arm64" | "x64" *)
  musl : bool;
  baseline : bool; (* avx2 = false *)
}

let all_build_targets =
  [
    { os = "linux"; arch = "arm64"; musl = false; baseline = false };
    { os = "linux"; arch = "x64"; musl = false; baseline = false };
    { os = "linux"; arch = "x64"; musl = false; baseline = true };
    { os = "linux"; arch = "arm64"; musl = true; baseline = false };
    { os = "linux"; arch = "x64"; musl = true; baseline = false };
    { os = "linux"; arch = "x64"; musl = true; baseline = true };
    { os = "darwin"; arch = "arm64"; musl = false; baseline = false };
    { os = "darwin"; arch = "x64"; musl = false; baseline = false };
    { os = "darwin"; arch = "x64"; musl = false; baseline = true };
    { os = "win32"; arch = "arm64"; musl = false; baseline = false };
    { os = "win32"; arch = "x64"; musl = false; baseline = false };
    { os = "win32"; arch = "x64"; musl = false; baseline = true };
  ]

(* targetName: <binary>-<os>-<arch>[-baseline][-musl] *)
let build_target_name ~binary target =
  String.concat "-"
    ([ binary; (if target.os = "win32" then "windows" else target.os);
       target.arch ]
    @ (if target.baseline then [ "baseline" ] else [])
    @ if target.musl then [ "musl" ] else [])

(* The bare <target> used in package/archive names (cli-<target>). *)
let build_target_suffix target =
  let name = build_target_name ~binary:"opencode" target in
  String.sub name 9 (String.length name - 9)

(* Bun compile target: targetName with the binary replaced by "bun". *)
let bun_compile_target target = build_target_name ~binary:"bun" target

(* Selection: an explicit --target filters by name (unknown is the
   verbatim error); --single keeps the host os/arch, never musl, and
   baseline only with --baseline; otherwise every target. *)
let select_build_targets ~requested ~single ~baseline_flag ~host_os ~host_arch =
  match requested with
  | Some requested ->
      let matches =
        List.filter
          (fun target ->
            build_target_name ~binary:"opencode" target
            = "opencode-" ^ requested)
          all_build_targets
      in
      if matches = [] then
        Error (Printf.sprintf "Unknown build target: %s" requested)
      else Ok matches
  | None ->
      if not single then Ok all_build_targets
      else
        Ok
          (List.filter
             (fun target ->
               target.os = host_os && target.arch = host_arch
               && not target.musl
               && (target.arch = "arm64"
                  || target.baseline = baseline_flag))
             all_build_targets)

(* GNU-style triple an OCaml cross toolchain would target. The
   original cross-compiles with Bun from one host; an OCaml build
   needs a cross compiler per triple, so this is the plan shape,
   not a claim that every triple builds on this host. *)
let cross_triple target =
  let cpu = if target.arch = "arm64" then "aarch64" else "x86_64" in
  match target.os with
  | "linux" -> cpu ^ "-linux-" ^ if target.musl then "musl" else "gnu"
  | "darwin" -> cpu ^ "-apple-darwin"
  | "win32" -> cpu ^ "-w64-mingw32"
  | os -> cpu ^ "-" ^ os

(* Native packages the original embeds per target (parcel watcher /
   iroh binding naming); Intel Macs have no iroh binding. *)
let parcel_watcher_package target =
  Printf.sprintf "@parcel/watcher-%s-%s%s" target.os target.arch
    (if target.os = "linux" then
       "-" ^ if target.musl then "musl" else "glibc"
     else "")

let iroh_binding_package target =
  if target.os = "darwin" && target.arch = "x64" then None
  else
    Some
      (Printf.sprintf "@number0/iroh-%s-%s%s" target.os target.arch
         (if target.os = "linux" then
            "-" ^ if target.musl then "musl" else "gnu"
          else if target.os = "win32" then "-msvc"
          else ""))

(* ---------- install download progress (root install script) ---------- *)

(* print_progress: width 50, filled ■ / empty ･, percent clamped to
   100, nothing when the length is unknown. The shell wraps it in
   \r + ORANGE ... NC on fd 4 (stderr). *)
let progress_percent ~bytes ~length =
  if length <= 0 then None
  else Some (min 100 (bytes * 100 / length))

let progress_bar ~bytes ~length =
  match progress_percent ~bytes ~length with
  | None -> None
  | Some percent ->
      let width = 50 in
      let on = percent * width / 100 in
      let repeat s n = String.concat "" (List.init n (fun _ -> s)) in
      Some
        (Printf.sprintf "%s%s %3d%%" (repeat "■" on)
           (repeat "･" (width - on))
           percent)

(* Custom progress only on non-Windows with a TTY stderr; otherwise
   the fallback is curl -f -# -L. *)
let use_custom_progress ~os ~stderr_tty = os <> "windows" && stderr_tty

let download_fallback_argv url =
  [ "curl"; "-f"; "-#"; "-L"; "--connect-timeout"; "10"; url ]

(* ---------- code signing shapes (.github/release) ---------- *)

(* sign-cli-macos.sh signs these three inside their npm tarballs;
   dry runs sign ad-hoc (identity "-", --timestamp=none). *)
let macos_sign_targets = [ "darwin-arm64"; "darwin-x64"; "darwin-x64-baseline" ]

let cli_entitlements_plist =
  {|<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
    <key>com.apple.security.cs.allow-jit</key>
    <true/>
    <key>com.apple.security.cs.allow-unsigned-executable-memory</key>
    <true/>
    <key>com.apple.security.cs.disable-executable-page-protection</key>
    <true/>
    <key>com.apple.security.cs.allow-dyld-environment-variables</key>
    <true/>
    <key>com.apple.security.cs.disable-library-validation</key>
    <true/>
</dict>
</plist>
|}

(* identity: first "Developer ID Application: ..." from
   security find-identity -v -p codesigning build.keychain *)
let developer_id_identity find_identity_output =
  let prefix = "\"Developer ID Application:" in
  let rec lines = function
    | [] -> None
    | line :: rest -> (
        let rec find i =
          if i + String.length prefix > String.length line then None
          else if String.sub line i (String.length prefix) = prefix then
            Some (i + 1)
          else find (i + 1)
        in
        match find 0 with
        | None -> lines rest
        | Some start -> (
            match String.index_from_opt line start '"' with
            | Some stop -> Some (String.sub line start (stop - start))
            | None -> lines rest))
  in
  lines (String.split_on_char '\n' find_identity_output)

let codesign_argv ~dry_run ~identity ~entitlements_path ~binary =
  let identity, timestamp =
    if dry_run then ("-", "--timestamp=none")
    else (identity, "--timestamp")
  in
  [ "codesign"; "--force"; timestamp; "--options"; "runtime";
    "--entitlements"; entitlements_path; "--sign"; identity; binary ]

let codesign_verify_argv ~binary =
  [ "codesign"; "--verify"; "--strict"; "--verbose=2"; binary ]

(* Bundle notarization (sign-macos-bundle.sh): notarytool submit
   --wait, then stapler staple/validate. The CLI tarballs are only
   codesigned, not notarized. *)
let notary_submit_argv ~archive ~key_path ~key_id ~issuer_id =
  [ "xcrun"; "notarytool"; "submit"; archive; "--key"; key_path; "--key-id";
    key_id; "--issuer"; issuer_id; "--wait" ]

let stapler_argv ~action ~target = [ "xcrun"; "stapler"; action; target ]

(* Windows: Authenticode verification requires a Valid signature and
   an RFC 3161 timestamp (sign-windows-archive.ps1 -Mode Pack). *)
let windows_publisher = "Anomaly Innovations, Inc https://anoma.ly/"

let authenticode_error ~path ~status ~has_timestamp =
  if status <> "Valid" then
    Some (Printf.sprintf "Invalid Authenticode signature on %s: %s" path status)
  else if not has_timestamp then
    Some (Printf.sprintf "Missing RFC 3161 timestamp on %s" path)
  else None

(* ---------- distribution channels (publish-*.sh) ---------- *)

(* Update-server distributions registered for the cli artifact.
   There is no scoop channel in the original; Windows is winget
   (manifests only, submission paused) plus the npm/install paths. *)
let cli_distributions = [ "npm"; "opencode"; "homebrew"; "aur" ]

let files_base_url ~version =
  Printf.sprintf "https://opencode.ai/files/bin/%s" version

(* publish_update body: {channel, name, distribution, version,
   metadata} POSTed to https://opencode.ai/update/api/publish. *)
let publish_update_body ~channel ~name ~distribution ~version ~metadata =
  Json.Object
    [ ("channel", Json.String channel); ("name", Json.String name);
      ("distribution", Json.String distribution);
      ("version", Json.String version); ("metadata", metadata) ]

let publish_update_url = "https://opencode.ai/update/api/publish"

(* Homebrew (render-homebrew.sh): Formula opencode-v2 in
   anomalyco/homebrew-tap; macOS archives are the signed zips, Linux
   the build archives; x64 uses the baseline builds. *)
let homebrew_formula ~version ~sha256_darwin_arm64 ~sha256_darwin_x64_baseline
    ~sha256_linux_arm64 ~sha256_linux_x64_baseline =
  let base = files_base_url ~version in
  Printf.sprintf
    {|# typed: false
# frozen_string_literal: true

class OpencodeV2 < Formula
  desc "OpenCode V2 - the AI coding agent for the terminal"
  homepage "https://github.com/anomalyco/opencode"
  version "%s"
  license "MIT"

  depends_on "ripgrep"
  conflicts_with "opencode", because: "both install an opencode binary"

  on_macos do
    if Hardware::CPU.arm?
      url "%s/opencode-darwin-arm64.zip"
      sha256 "%s"
    else
      url "%s/opencode-darwin-x64-baseline.zip"
      sha256 "%s"
    end
  end

  on_linux do
    if Hardware::CPU.arm?
      url "%s/opencode-linux-arm64.tar.gz"
      sha256 "%s"
    else
      url "%s/opencode-linux-x64-baseline.tar.gz"
      sha256 "%s"
    end
  end

  def install
    bin.install "opencode"
  end
end
|}
    version base sha256_darwin_arm64 base sha256_darwin_x64_baseline base
    sha256_linux_arm64 base sha256_linux_x64_baseline

let homebrew_tap_repo = "git@github.com:anomalyco/homebrew-tap.git"
let homebrew_formula_path = "opencode-v2.rb"

let homebrew_commit_message ~version =
  Printf.sprintf "chore: update opencode-v2 to %s" version

let homebrew_metadata =
  Json.Object [ ("package", Json.String "anomalyco/tap/opencode-v2") ]

(* AUR (render-aur.sh): opencode-beta installs the published npm
   tarballs; pkgver replaces - with . *)
let aur_pkgver ~version = String.map (fun c -> if c = '-' then '.' else c) version

let aur_pkgbuild ~version ~sha256_license ~sha256_shim ~sha256_x64
    ~sha256_arm64 =
  let pkgver = aur_pkgver ~version in
  Printf.sprintf
    {|# Maintainer: Dax <mail@thdxr.com>
pkgname=opencode-beta
pkgver=%s
pkgrel=1
pkgdesc='OpenCode beta - the AI coding agent for the terminal'
url='https://github.com/anomalyco/opencode'
arch=('x86_64' 'aarch64')
license=('MIT')
depends=('glibc' 'gcc-libs' 'ripgrep')
provides=('opencode' 'opencode2')
conflicts=('opencode' 'opencode2')
options=('!strip' '!debug')
source=('LICENSE' 'opencode2')
sha256sums=('%s' '%s')
source_x86_64=('opencode-beta-%s-x86_64.tgz::https://registry.npmjs.org/@opencode/cli-linux-x64-baseline/-/cli-linux-x64-baseline-%s.tgz')
sha256sums_x86_64=('%s')
source_aarch64=('opencode-beta-%s-aarch64.tgz::https://registry.npmjs.org/@opencode/cli-linux-arm64/-/cli-linux-arm64-%s.tgz')
sha256sums_aarch64=('%s')

package() {
  install -Dm755 "$srcdir/package/bin/opencode" "$pkgdir/usr/bin/opencode"
  install -Dm755 "$srcdir/opencode2" "$pkgdir/usr/bin/opencode2"
  install -Dm644 "$srcdir/LICENSE" "$pkgdir/usr/share/licenses/$pkgname/LICENSE"
}
|}
    pkgver sha256_license sha256_shim pkgver version sha256_x64 pkgver version
    sha256_arm64

let aur_srcinfo ~version ~sha256_license ~sha256_shim ~sha256_x64 ~sha256_arm64
    =
  let pkgver = aur_pkgver ~version in
  let t = "\t" in
  String.concat ""
    [
      "pkgbase = opencode-beta\n";
      t ^ "pkgdesc = OpenCode beta - the AI coding agent for the terminal\n";
      t ^ "pkgver = " ^ pkgver ^ "\n";
      t ^ "pkgrel = 1\n";
      t ^ "url = https://github.com/anomalyco/opencode\n";
      t ^ "arch = x86_64\n";
      t ^ "arch = aarch64\n";
      t ^ "license = MIT\n";
      t ^ "depends = glibc\n";
      t ^ "depends = gcc-libs\n";
      t ^ "depends = ripgrep\n";
      t ^ "provides = opencode\n";
      t ^ "provides = opencode2\n";
      t ^ "conflicts = opencode\n";
      t ^ "conflicts = opencode2\n";
      t ^ "options = !strip\n";
      t ^ "options = !debug\n";
      t ^ "source = LICENSE\n";
      t ^ "source = opencode2\n";
      t ^ "sha256sums = " ^ sha256_license ^ "\n";
      t ^ "sha256sums = " ^ sha256_shim ^ "\n";
      t
      ^ Printf.sprintf
          "source_x86_64 = opencode-beta-%s-x86_64.tgz::https://registry.npmjs.org/@opencode/cli-linux-x64-baseline/-/cli-linux-x64-baseline-%s.tgz\n"
          pkgver version;
      t ^ "sha256sums_x86_64 = " ^ sha256_x64 ^ "\n";
      t
      ^ Printf.sprintf
          "source_aarch64 = opencode-beta-%s-aarch64.tgz::https://registry.npmjs.org/@opencode/cli-linux-arm64/-/cli-linux-arm64-%s.tgz\n"
          pkgver version;
      t ^ "sha256sums_aarch64 = " ^ sha256_arm64 ^ "\n";
      "\npkgname = opencode-beta\n";
    ]

let aur_repo = "ssh://aur@aur.archlinux.org/opencode-beta.git"

let aur_metadata =
  Json.Object [ ("package", Json.String "opencode-beta") ]

(* WinGet (render-winget.sh): Anomaly.OpenCode manifests, schema
   1.12.0, uppercase sha256; submission paused in the original. *)
let winget_manifests ~version ~release_date ~sha256_x64_baseline ~sha256_arm64
    =
  let base = files_base_url ~version in
  let header kind =
    Printf.sprintf
      "# yaml-language-server: $schema=https://aka.ms/winget-manifest.%s.1.12.0.schema.json\n\nPackageIdentifier: Anomaly.OpenCode\nPackageVersion: %s\n"
      kind version
  in
  let footer kind =
    Printf.sprintf "ManifestType: %s\nManifestVersion: 1.12.0\n" kind
  in
  let upper = String.uppercase_ascii in
  [
    ( "Anomaly.OpenCode/Anomaly.OpenCode.yaml",
      header "version" ^ "DefaultLocale: en-US\n" ^ footer "version" );
    ( "Anomaly.OpenCode/Anomaly.OpenCode.installer.yaml",
      header "installer"
      ^ Printf.sprintf
          "InstallerType: zip\nNestedInstallerType: portable\nNestedInstallerFiles:\n- RelativeFilePath: opencode.exe\n  PortableCommandAlias: opencode\nCommands:\n- opencode\nInstallers:\n- Architecture: x64\n  InstallerUrl: %s/opencode-windows-x64-baseline.zip\n  InstallerSha256: %s\n- Architecture: arm64\n  InstallerUrl: %s/opencode-windows-arm64.zip\n  InstallerSha256: %s\nReleaseDate: %s\n"
          base (upper sha256_x64_baseline) base (upper sha256_arm64)
          release_date
      ^ footer "installer" );
    ( "Anomaly.OpenCode/Anomaly.OpenCode.locale.en-US.yaml",
      header "defaultLocale"
      ^ "PackageLocale: en-US\nPublisher: OpenCode\nPublisherUrl: https://anoma.ly/\nPublisherSupportUrl: https://github.com/anomalyco/opencode/issues\nPrivacyUrl: https://opencode.ai/legal/privacy-policy\nPackageName: OpenCode CLI\nPackageUrl: https://opencode.ai/\nLicense: MIT\nLicenseUrl: https://github.com/anomalyco/opencode/blob/HEAD/LICENSE\nShortDescription: The open source AI coding agent for the terminal.\nMoniker: opencode\nTags:\n- ai\n- coding-agent\n- developer-tools\nDocumentations:\n- DocumentLabel: Docs\n  DocumentUrl: https://opencode.ai/docs\n"
      ^ footer "defaultLocale" );
  ]

(* Docker (publish-docker.sh): multi-arch OCI archive copied to
   ghcr.io/anomalyco/opencode:<version> with skopeo, no build. *)
let docker_image_ref ~version =
  Printf.sprintf "ghcr.io/anomalyco/opencode:%s" version

let docker_copy_argv ~version ~image_tar =
  [ "skopeo"; "copy"; "--all"; "oci-archive:" ^ image_tar;
    "docker://" ^ docker_image_ref ~version ]

(* Dry run gate shared by the publish scripts. *)
let dry_run_of_env value = value = Some "true"
