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

(* bun or node: either satisfies the JS host. *)
let js_host_missing ?path () =
  not (present ?path "bun" || present ?path "node")

let install_hint names =
  let pkgs = String.concat " " names in
  if present "apt-get" then "sudo apt install " ^ pkgs
  else if present "brew" then "brew install " ^ pkgs
  else if present "pacman" then "sudo pacman -S " ^ pkgs
  else if present "dnf" then "sudo dnf install " ^ pkgs
  else "install with your system package manager: " ^ pkgs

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
          ^ install_hint (List.map (fun d -> d.name) missing_required);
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

let first_run_message ?path () =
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
    else
      [
        "Install the missing ones with:";
        "  " ^ install_hint missing_names;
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
