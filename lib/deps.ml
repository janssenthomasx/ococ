(* Startup system-dependency check (user-requested; the original
   bundles its runtime, this build uses system tools and must not
   bundle them). Required tools gate startup with a clear message
   instead of a TUI that silently cannot submit/persist; optional
   tools only warn. External commands used at runtime, from grep
   of execvp/create_process/run_capture across lib/:
   required: sqlite3 (session/credential DB).
   optional: curl (HTTP fallback when the bundled sqrequest is
   absent; provider/catalog/OAuth/MCP/webfetch all run through
   sqrequest first, so a system without curl still works),
   zstd/gzip (body compression; plain fallback), ffmpeg
   (image resize), git (project/worktree/snapshot), openssl
   (AWS/GCP credential signing), rg (grep tool fast path),
   bash/sh (shell tool). Bun/Node are NOT dependencies (0.1.13):
   provider requests run through the bundled sqrequest program
   next to the executable, so deps never reports bun missing. *)

type dep = { name : string; purpose : string; required : bool }

let required_deps =
  [
    { name = "sqlite3"; purpose = "session and credential database"; required = true };
  ]

let optional_deps =
  [
    { name = "curl"; purpose = "HTTP fallback if sqrequest is missing"; required = false };
    { name = "zstd"; purpose = "request compression (falls back to plain)"; required = false };
    { name = "gzip"; purpose = "request compression (falls back to plain)"; required = false };
    { name = "ffmpeg"; purpose = "image resizing"; required = false };
    { name = "git"; purpose = "project, worktree and snapshot features"; required = false };
    { name = "openssl"; purpose = "cloud credential signing"; required = false };
    { name = "rg"; purpose = "fast grep tool"; required = false };
  ]

(* Detection mirrors runtime resolution, which mirrors the
   original: [which] searches PATH with the global bin directory
   appended (util/which.ts), rg additionally honors
   OPENCODE_RIPGREP_PATH and the copy the original downloads to
   bin/ripgrep/<version>/rg (ripgrep/binary.ts [installed]), and
   ffmpeg honors OPENCODE_FFMPEG_PATH. Checking PATH alone
   reported tools installed in the global bin (or pointed to by
   the env overrides) as missing while the runtime used them,
   and vice versa. A directory named like the tool is not an
   executable (which requires a regular file). *)
let env_override name =
  match name with
  | "rg" -> Some "OPENCODE_RIPGREP_PATH"
  | "ffmpeg" -> Some "OPENCODE_FFMPEG_PATH"
  | _ -> None

let downloaded_rg bin =
  let root = Filename.concat bin "ripgrep" in
  let candidate dir = Filename.concat (Filename.concat root dir) "rg" in
  if Which_util.is_executable (candidate "16.0.0") then
    Some (candidate "16.0.0")
  else
    match Sys.readdir root with
    | exception Sys_error _ -> None
    | entries ->
        Array.to_list entries |> List.sort String.compare
        |> List.find_map (fun dir ->
               let path = candidate dir in
               if Which_util.is_executable path then Some path else None)

let find_tool ?(path = None) ?(bin = None) ?(getenv = None) name =
  let getenv =
    match getenv with
    | Some getenv -> getenv
    | None -> if path = None then Sys.getenv_opt else fun _ -> None
  in
  let env =
    match path with
    | Some path -> Some [ ("PATH", path) ]
    | None -> None
  in
  (* OPENCODE_FFMPEG_PATH is authoritative when set (a stale
     override disables resizing, matching Image_resize), while
     OPENCODE_RIPGREP_PATH falls through like the original. *)
  match (name, getenv "OPENCODE_FFMPEG_PATH") with
  | "ffmpeg", Some override when override <> "" ->
      if Which_util.is_executable override then Some override else None
  | _ -> (
      match Which_util.which ?env ?bin name with
      | Some _ as found -> found
      | None -> (
      match env_override name with
      | Some var -> (
          match getenv var with
          | Some override
            when override <> "" && Which_util.is_executable override ->
              Some override
          | _ -> (
              match (name, bin) with
              | "rg", Some bin -> downloaded_rg bin
              | _ -> None))
          | None -> None))

let find_in_path ?(path = None) ?(bin = None) ?(getenv = None) name = find_tool ~path ~bin ~getenv name

let present ?(path = None) ?(bin = None) ?(getenv = None) name =
  Option.is_some (find_tool ~path ~bin ~getenv name)

let missing ?(path = None) ?(bin = None) ?(getenv = None) deps =
  List.filter (fun dep -> not (present ~path ~bin ~getenv dep.name)) deps

(* Package managers we can drive for the install prompt. Detection
   order matches the manual hint below. *)
type manager = Apt | Brew | Pacman | Dnf

let detect_manager ?(path = None) () =
  if present ~path "apt-get" then Some Apt
  else if present ~path "brew" then Some Brew
  else if present ~path "pacman" then Some Pacman
  else if present ~path "dnf" then Some Dnf
  else None

(* Tool name -> package name per manager. *)
let package_name manager name =
  match (manager, name) with
  | _, "rg" -> "ripgrep"
  | Apt, "sqlite3" -> "sqlite3"
  | _, "sqlite3" -> "sqlite"
  | _, name -> name

let install_hint ?(path = None) names =
  match detect_manager ~path () with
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
let install_argv ?(path = None) ~euid manager names =
  let pkgs = List.map (package_name manager) names in
  let base =
    match manager with
    | Apt -> "apt-get" :: "install" :: "-y" :: pkgs
    | Brew -> "brew" :: "install" :: pkgs
    | Pacman -> "pacman" :: "-S" :: "--noconfirm" :: pkgs
    | Dnf -> "dnf" :: "install" :: "-y" :: pkgs
  in
  if manager = Brew || euid = 0 then Some base
  else if present ~path "sudo" then Some ("sudo" :: base)
  else None

(* Returns (exit_code option, message): Some code = do not start. *)
let check ?(path = None) ?(bin = None) ?(getenv = None) () =
  let missing_required = missing ~path ~bin ~getenv required_deps in
  let missing_optional = missing ~path ~bin ~getenv optional_deps in
  let optional_names = List.map (fun d -> d.name) missing_optional in
  if missing_required <> [] then
    let lines =
      [ "opencode: missing required system dependencies:" ]
      @ List.map
          (fun d -> Printf.sprintf "  %s - %s" d.name d.purpose)
          missing_required
      @ [
          "Install them, then run opencode again:";
          "  "
          ^ install_hint ~path (List.map (fun d -> d.name) missing_required);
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

let first_run_message ?(path = None) ?(bin = None) ?(getenv = None) ?(hint = true) () =
  let line dep =
    Printf.sprintf "  [%s] %s (%s) - %s"
      (if present ~path ~bin ~getenv dep.name then "installed" else "missing")
      dep.name
      (if dep.required then "required" else "optional")
      dep.purpose
  in
  let missing_names =
    List.map (fun d -> d.name) (missing ~path ~bin ~getenv (required_deps @ optional_deps))
  in
  String.concat "\n"
    ([
       "opencode: first run - system dependencies:";
     ]
    @ List.map line required_deps
    @ List.map line optional_deps
    @
    if missing_names = [] then [ "All dependencies are installed." ]
    else if not hint then []
    else
      [
        "Install the missing ones with:";
        "  " ^ install_hint ~path missing_names;
      ])

let first_run ?(path = None) ?(bin = None) ?(getenv = None) ~state_dir () =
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
    Some (first_run_message ~path ~bin ~getenv ())
  end

(* ---------- install prompt (user-requested) ----------
   On first run, and on later runs while required tools are
   missing, list every missing dependency with its purpose, then
   ask in English whether to install them now (y/n). Yes runs the
   detected package manager (sudo when needed, command shown) and
   re-checks; no (or EOF, or no package manager, or not a TTY)
   keeps the plain check behaviour above. Dependencies are never
   bundled. IO is injected for tests. *)

let missing_all ?(path = None) ?(bin = None) ?(getenv = None) () =
  missing ~path ~bin ~getenv (required_deps @ optional_deps)

let missing_list_message deps =
  String.concat "\n"
    ("Some system dependencies are missing:"
     :: List.map
          (fun d ->
            Printf.sprintf "  %s (%s) - %s"
              d.name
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

let gate ?(path = None) ?(bin = None) ?(getenv = None) ~state_dir ~interactive ~read_line ~write ~run_command
    ~euid () =
  let first = not (Sys.file_exists (marker_path state_dir)) in
  let missing_deps = missing_all ~path ~bin ~getenv () in
  let required_missing =
    List.exists (fun d -> d.required) missing_deps
  in
  let prompt_argv =
    if
      interactive && missing_deps <> [] && (first || required_missing)
    then
      match detect_manager ~path () with
      | Some manager ->
          install_argv ~path ~euid manager
            (List.map (fun d -> d.name) missing_deps)
      | None -> None
    else None
  in
  if first then begin
    (* write the marker (first_run) but print the list ourselves
       so the manual install hint can be suppressed when the
       prompt follows *)
    ignore (first_run ~path ~bin ~getenv ~state_dir ());
    write
      (first_run_message ~path ~bin ~getenv ~hint:(prompt_argv = None) () ^ "\n")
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
  let exit_code, message = check ~path ~bin ~getenv () in
  { exit_code; message }
