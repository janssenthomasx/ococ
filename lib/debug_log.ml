(* Opt-in diagnostic log for field reports (user request
   2026-12-18: WSL free-model failure, send the log back).
   Enabled by OPENCODE_DEBUG_LOG=1 or --log-level debug|all.
   Writes to <data>/log/opencode-debug-<timestamp>-<pid>.log
   (the Global_paths log directory, e.g.
   ~/.local/share/opencode/log/), creating the directory.
   The path is printed to stderr at startup so the user can
   find and send the file. Default off: [enabled] is one ref
   read and [log] returns immediately.

   Never record secrets: callers pass host/path only (no
   query, no headers, no body), and [redact] scrubs token
   shapes out of free text (error messages) as a backstop. *)

let mutex = Mutex.create ()
let state : [ `Unset | `Off | `On of out_channel * string ] ref =
  ref `Unset

let env_enabled () =
  match Sys.getenv_opt "OPENCODE_DEBUG_LOG" with
  | Some ("1" | "true" | "TRUE" | "yes") -> true
  | _ -> false

let args_enabled args =
  let rec go = function
    | "--log-level" :: value :: _ ->
        List.mem (String.lowercase_ascii value) [ "debug"; "all"; "trace" ]
    | arg :: rest ->
        let prefix = "--log-level=" in
        if
          String.length arg > String.length prefix
          && String.sub arg 0 (String.length prefix) = prefix
        then
          List.mem
            (String.lowercase_ascii
               (String.sub arg (String.length prefix)
                  (String.length arg - String.length prefix)))
            [ "debug"; "all"; "trace" ]
        else go rest
    | [] -> false
  in
  go args

let mkdir_p dir =
  let rec go path =
    if path <> "" && path <> "/" && not (Sys.file_exists path) then begin
      go (Filename.dirname path);
      try Unix.mkdir path 0o755 with Unix.Unix_error _ -> ()
    end
  in
  go dir

let timestamp () =
  let t = Unix.localtime (Unix.gettimeofday ()) in
  Printf.sprintf "%04d%02d%02d-%02d%02d%02d" (t.Unix.tm_year + 1900)
    (t.Unix.tm_mon + 1) t.Unix.tm_mday t.Unix.tm_hour t.Unix.tm_min
    t.Unix.tm_sec

let clock () =
  let now = Unix.gettimeofday () in
  let t = Unix.localtime now in
  Printf.sprintf "%02d:%02d:%02d.%03d" t.Unix.tm_hour t.Unix.tm_min
    t.Unix.tm_sec
    (int_of_float ((now -. floor now) *. 1000.))

let read_first_line path =
  try
    let ic = open_in path in
    let line = try input_line ic with End_of_file -> "" in
    close_in ic;
    String.trim line
  with Sys_error _ -> ""

let contains_ci haystack needle =
  let h = String.lowercase_ascii haystack in
  let n = String.lowercase_ascii needle in
  let rec go i =
    i + String.length n <= String.length h
    && (String.sub h i (String.length n) = n || go (i + 1))
  in
  String.length n > 0 && go 0

let os_description () =
  let ostype = read_first_line "/proc/sys/kernel/ostype" in
  let osrelease = read_first_line "/proc/sys/kernel/osrelease" in
  let wsl =
    contains_ci osrelease "microsoft" || contains_ci osrelease "wsl"
    || Sys.getenv_opt "WSL_DISTRO_NAME" <> None
    || Sys.getenv_opt "WSL_INTEROP" <> None
  in
  Printf.sprintf "os_type=%s ostype=%s osrelease=%s wsl=%b%s" Sys.os_type
    (if ostype = "" then "?" else ostype)
    (if osrelease = "" then "?" else osrelease)
    wsl
    (match Sys.getenv_opt "WSL_DISTRO_NAME" with
     | Some distro -> " wsl_distro=" ^ distro
     | None -> "")

(* Scrub credential shapes from free text. Token characters
   after a known prefix / sensitive key are replaced. *)
let redact text =
  let n = String.length text in
  let buf = Buffer.create n in
  let is_token_char c =
    (c >= 'a' && c <= 'z')
    || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9')
    || c = '-' || c = '_' || c = '.' || c = '~' || c = '+' || c = '/'
    || c = '='
  in
  let prefixes =
    [
      "bearer ";
      "sk-";
      "sk_";
      "ghp_";
      "gho_";
      "github_pat_";
      "xoxb-";
      "xoxp-";
      "akia";
    ]
  in
  let sensitive_keys =
    [
      "authorization";
      "api_key";
      "api-key";
      "apikey";
      "access_token";
      "refresh_token";
      "token";
      "secret";
      "password";
      "x-api-key";
    ]
  in
  let lower = String.lowercase_ascii text in
  let starts_with_at i prefix =
    i + String.length prefix <= n
    && String.sub lower i (String.length prefix) = prefix
  in
  let rec skip_token i =
    if i < n && is_token_char text.[i] then skip_token (i + 1) else i
  in
  let rec go i =
    if i >= n then ()
    else
      match List.find_opt (starts_with_at i) prefixes with
      | Some prefix ->
          Buffer.add_string buf (String.sub text i (String.length prefix));
          Buffer.add_string buf "[redacted]";
          go (skip_token (i + String.length prefix))
      | None -> (
          match List.find_opt (starts_with_at i) sensitive_keys with
          | Some key ->
              (* key, then separators (:=, quotes, spaces), then
                 the value token if any. *)
              Buffer.add_string buf (String.sub text i (String.length key));
              let j = ref (i + String.length key) in
              while
                !j < n
                && List.mem text.[!j] [ ' '; '\t'; ':'; '='; '"'; '\'' ]
              do
                Buffer.add_char buf text.[!j];
                incr j
              done;
              if !j < n && is_token_char text.[!j] then begin
                Buffer.add_string buf "[redacted]";
                go (skip_token !j)
              end
              else go !j
          | None ->
              Buffer.add_char buf text.[i];
              go (i + 1))
  in
  go 0;
  Buffer.contents buf

let truncate ?(max = 500) text =
  if String.length text <= max then text
  else String.sub text 0 max ^ "...[truncated]"

let write_line line =
  match !state with
  | `On (oc, _) ->
      Mutex.lock mutex;
      (try
         output_string oc (clock ());
         output_char oc ' ';
         output_string oc (redact line);
         output_char oc '\n';
         flush oc
       with Sys_error _ -> ());
      Mutex.unlock mutex
  | _ -> ()

let enabled () =
  match !state with
  | `On _ -> true
  | `Off -> false
  | `Unset -> env_enabled ()

let log line = if enabled () then write_line line

let logf fmt = Printf.ksprintf log fmt

let path () =
  match !state with `On (_, path) -> Some path | _ -> None

(* Idempotent. [args] is the CLI argv tail; [version] is the
   aligned opencode version. Also called lazily (env only)
   from [ensure] when a request happens without CLI init. *)
let init ?(args = []) ?(version = "?") () =
  match !state with
  | `On _ | `Off -> ()
  | `Unset ->
      if not (env_enabled () || args_enabled args) then state := `Off
      else begin
        let log_dir = (Global_paths.current ()).Global_paths.log in
        mkdir_p log_dir;
        let file =
          Filename.concat log_dir
            (Printf.sprintf "opencode-debug-%s-%d.log" (timestamp ())
               (Unix.getpid ()))
        in
        match open_out_gen [ Open_append; Open_creat; Open_text ] 0o600 file with
        | exception Sys_error message ->
            state := `Off;
            Printf.eprintf
              "opencode: debug log disabled, cannot open %s: %s\n%!" file
              message
        | oc ->
            state := `On (oc, file);
            (* Announce only the explicit env opt-in: --log-level
               debug|all must stay byte-identical to the original
               (e.g. --log-level debug --help prints no extra
               line). *)
            if env_enabled () then
              Printf.eprintf "opencode: debug log: %s\n%!" file;
            logf "debug log started version=%s exe=%s pid=%d" version
              Sys.executable_name (Unix.getpid ());
            log (os_description ());
            logf "transport_env=%s sqrequest_env=%s"
              (Option.value (Sys.getenv_opt "OPENCODE_TRANSPORT")
                 ~default:"(unset)")
              (match Sys.getenv_opt "OPENCODE_SQREQUEST" with
               | Some path -> path
               | None -> "(unset)")
      end

let ensure () =
  match !state with `Unset -> init () | _ -> ()

(* For tests: reset so a fresh init can run in-process. *)
let reset_for_test () =
  (match !state with
   | `On (oc, _) -> (try close_out oc with Sys_error _ -> ())
   | _ -> ());
  state := `Unset
