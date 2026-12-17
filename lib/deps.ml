(* Startup system-dependency check (user-requested; the original
   bundles its runtime, this build uses system tools and must not
   bundle them). Required tools gate startup with a clear message
   instead of a TUI that silently cannot submit/persist; optional
   tools only warn. External commands used at runtime, from grep
   of execvp/create_process/run_capture across lib/:
   required: sqlite3 (session/credential DB), curl (provider
   transport, catalog, OAuth).
   optional: zstd/gzip (body compression; plain fallback), ffmpeg
   (image resize), git (project/worktree/snapshot), bun|node
   (codemode/plugin JS host), openssl (AWS/GCP credential signing),
   rg (grep tool fast path), bash/sh (shell tool). *)

type dep = { name : string; purpose : string; required : bool }

let required_deps =
  [
    { name = "sqlite3"; purpose = "session and credential database"; required = true };
    { name = "curl"; purpose = "provider requests and model catalog"; required = true };
  ]

let optional_deps =
  [
    { name = "zstd"; purpose = "request compression (falls back to plain)"; required = false };
    { name = "gzip"; purpose = "request compression (falls back to plain)"; required = false };
    { name = "ffmpeg"; purpose = "image resizing"; required = false };
    { name = "git"; purpose = "project, worktree and snapshot features"; required = false };
    { name = "openssl"; purpose = "cloud credential signing"; required = false };
    { name = "rg"; purpose = "fast grep tool"; required = false };
  ]

let find_in_path ?(path = Sys.getenv_opt "PATH") name =
  match path with
  | None -> None
  | Some path ->
      String.split_on_char ':' path
      |> List.find_map (fun dir ->
             let dir = if dir = "" then "." else dir in
             let candidate = Filename.concat dir name in
             try
               Unix.access candidate [ Unix.X_OK ];
               Some candidate
             with Unix.Unix_error _ -> None)

let present ?path name = Option.is_some (find_in_path ?path name)

let missing ?path deps =
  List.filter (fun dep -> not (present ?path dep.name)) deps

(* bun or node: either satisfies the JS host. Bun is also looked
   up in its well-known install locations (Bun_path), matching
   the provider transport, so deps does not report bun missing
   when ~/.bun/bin/bun exists off PATH. *)
let bun_present ?path () =
  Bun_path.present
    ?path:(match path with Some (Some p) -> Some p | _ -> None)
    ()

let js_host_missing ?path () =
  not (bun_present ?path () || present ?path "node")

(* Package managers we can drive for the install prompt. Detection
   order matches the manual hint below. *)
type manager = Apt | Brew | Pacman | Dnf

let detect_manager ?path () =
  if present ?path "apt-get" then Some Apt
  else if present ?path "brew" then Some Brew
  else if present ?path "pacman" then Some Pacman
  else if present ?path "dnf" then Some Dnf
  else None

(* Tool name -> package name per manager. The JS host installs node
   (bun is not in the system repositories; the first-run list notes
   free models need bun). *)
let package_name manager name =
  match (manager, name) with
  | _, "rg" -> "ripgrep"
  | Apt, "bun" -> "nodejs"
  | Brew, "bun" -> "node"
  | (Pacman | Dnf), "bun" -> "nodejs"
  | Apt, "sqlite3" -> "sqlite3"
  | _, "sqlite3" -> "sqlite"
  | _, name -> name

let install_hint ?path names =
  match detect_manager ?path () with
  | Some manager ->
      let pkgs =
        String.concat " " (List.map (package_name manager) names)
      in
      (match manager with
       | Apt -> "sudo apt install " ^ pkgs
       | Brew -> "brew install " ^ pkgs
       | Pacman -> "sudo pacman -S " ^ pkgs
       | Dnf -> "sudo dnf install " ^ pkgs)
  | None ->
      "install with your system package manager: " ^ String.concat " " names

(* Non-interactive install command for [names] (tool names). sudo
   is prefixed when not root (never for brew); None when sudo would
   be needed but is not available. *)
let install_argv ?path ~euid manager names =
  let pkgs = List.map (package_name manager) names in
  let base =
    match manager with
    | Apt -> "apt-get" :: "install" :: "-y" :: pkgs
    | Brew -> "brew" :: "install" :: pkgs
    | Pacman -> "pacman" :: "-S" :: "--noconfirm" :: pkgs
    | Dnf -> "dnf" :: "install" :: "-y" :: pkgs
  in
  if manager = Brew || euid = 0 then Some base
  else if present ?path "sudo" then Some ("sudo" :: base)
  else None

(* Returns (exit_code option, message): Some code = do not start. *)
let check ?path () =
  let missing_required = missing ?path required_deps in
  let missing_optional = missing ?path optional_deps in
  let optional_names =
    List.map (fun d -> d.name) missing_optional
    @ if js_host_missing ?path () then [ "bun (or node)" ] else []
  in
  if missing_required <> [] then
    let lines =
      [ "opencode: missing required system dependencies:" ]
      @ List.map
          (fun d -> Printf.sprintf "  %s - %s" d.name d.purpose)
          missing_required
      @ [
          "Install them, then run opencode again:";
          "  "
          ^ install_hint ?path (List.map (fun d -> d.name) missing_required);
        ]
    in
    (Some 1, String.concat "\n" lines)
  else if optional_names <> [] then
    ( None,
      "opencode: optional tools not found (some features disabled): "
      ^ String.concat ", " optional_names )
  else (None, "")

(* First run: full dependency list with installed status and one
   combined install command for whatever is missing. The marker
   lives in the state directory; later runs only surface missing
   required tools (check above). *)
let marker_path state_dir = Filename.concat state_dir "deps-checked"

let first_run_message ?path ?(hint = true) () =
  let line dep =
    Printf.sprintf "  [%s] %s (%s) - %s"
      (if present ?path dep.name then "installed" else "missing")
      dep.name
      (if dep.required then "required" else "optional")
      dep.purpose
  in
  let js_ok = not (js_host_missing ?path ()) in
  let missing_names =
    List.map (fun d -> d.name) (missing ?path (required_deps @ optional_deps))
    @ if js_ok then [] else [ "bun" ]
  in
  String.concat "\n"
    ([
       "opencode: first run - system dependencies:";
     ]
    @ List.map line required_deps
    @ List.map line optional_deps
    @ [
        Printf.sprintf
          "  [%s] bun or node (optional) - codemode/plugin JS host; bun also carries provider requests (free models need it)"
          (if js_ok then "installed" else "missing");
      ]
    @
    if missing_names = [] then [ "All dependencies are installed." ]
    else if not hint then []
    else
      [
        "Install the missing ones with:";
        "  " ^ install_hint ?path missing_names;
      ])

let first_run ?path ~state_dir () =
  let marker = marker_path state_dir in
  if Sys.file_exists marker then None
  else begin
    (try
       let rec mkdir_p dir =
         if dir <> "" && dir <> "." && not (Sys.file_exists dir) then begin
           mkdir_p (Filename.dirname dir);
           try Unix.mkdir dir 0o755
           with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
         end
       in
       mkdir_p state_dir;
       let oc = open_out marker in
       output_string oc "1\n";
       close_out oc
     with _ -> ());
    Some (first_run_message ?path ())
  end

(* ---------- install prompt (user-requested) ----------
   On first run, and on later runs while required tools are
   missing, list every missing dependency with its purpose, then
   ask in English whether to install them now (y/n). Yes runs the
   detected package manager (sudo when needed, command shown) and
   re-checks; no (or EOF, or no package manager, or not a TTY)
   keeps the plain check behaviour above. Dependencies are never
   bundled. IO is injected for tests. *)

let js_dep =
  {
    name = "bun";
    purpose =
      "codemode/plugin JS host; bun also carries provider requests \
       (free models need it)";
    required = false;
  }

let missing_all ?path () =
  missing ?path (required_deps @ optional_deps)
  @ if js_host_missing ?path () then [ js_dep ] else []

let missing_list_message deps =
  String.concat "\n"
    ("Some system dependencies are missing:"
     :: List.map
          (fun d ->
            Printf.sprintf "  %s (%s) - %s"
              (if d.name = "bun" then "bun (or node)" else d.name)
              (if d.required then "required" else "optional")
              d.purpose)
          deps)

let yes_answer = function
  | None -> false
  | Some line ->
      let line = String.lowercase_ascii (String.trim line) in
      line = "y" || line = "yes"

(* Default install runner: inherit the terminal so sudo can ask
   for a password and the package manager can show progress. *)
let run_install argv =
  match argv with
  | [] -> 1
  | prog :: _ -> (
      try
        let pid =
          Unix.create_process prog (Array.of_list argv) Unix.stdin
            Unix.stdout Unix.stderr
        in
        match Unix.waitpid [] pid with
        | _, Unix.WEXITED code -> code
        | _, Unix.WSIGNALED _ | _, Unix.WSTOPPED _ -> 1
      with Unix.Unix_error _ -> 1)

type gate_result = { exit_code : int option; message : string }

let gate ?path ~state_dir ~interactive ~read_line ~write ~run_command
    ~euid () =
  let first = not (Sys.file_exists (marker_path state_dir)) in
  let missing_deps = missing_all ?path () in
  let required_missing =
    List.exists (fun d -> d.required) missing_deps
  in
  let prompt_argv =
    if
      interactive && missing_deps <> [] && (first || required_missing)
    then
      match detect_manager ?path () with
      | Some manager ->
          install_argv ?path ~euid manager
            (List.map (fun d -> d.name) missing_deps)
      | None -> None
    else None
  in
  if first then begin
    (* write the marker (first_run) but print the list ourselves
       so the manual install hint can be suppressed when the
       prompt follows *)
    ignore (first_run ?path ~state_dir ());
    write
      (first_run_message ?path ~hint:(prompt_argv = None) () ^ "\n")
  end;
  (match prompt_argv with
   | Some argv ->
       write (missing_list_message missing_deps ^ "\n");
       write "Install them now? (y/n) ";
       if yes_answer (read_line ()) then begin
         write
           ("Running: " ^ String.concat " " argv ^ "\n");
         let code = run_command argv in
         if code <> 0 then
           write
             (Printf.sprintf
                "opencode: dependency install failed (exit %d).\n" code)
       end
   | None -> ());
  let exit_code, message = check ?path () in
  { exit_code; message }
