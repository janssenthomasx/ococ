(* TUI real-data feeding, 1:1 opencode data sources:
   - DialogOpen: session.list {limit:50, order:desc, parentID:null,
     archived:false} + project sync (dialog-open.tsx); matched
     session id lookup exempt from child/archived filtering.
   - DialogPair: Promise.all([server.info(), server.pair()])
     (dialog-pair.tsx) over the in-process server handlers.
   - DialogUpdate: update-notification check against the updater
     release endpoint (services/updater.ts release()).
   - DialogExperiments: config.experimental in the TUI config,
     flag entries resolved through flagEnabled / env lock
     (dialog-experiments.tsx + config/flag.ts).
   - DialogStash: <state>/prompt-stash.jsonl, JSONL entries
     {prompt, timestamp}, capped at 50 (prompt/stash.tsx).
   - DialogShellOutput: shell.get + shell.output paging, 64KiB
     tail, 1s poll (dialog-shell-output.tsx).
   - DialogUsage: location usage limits; null (signed out) vs
     loaded limits vs loading (component/usage.tsx).
   Fetchers are injectable for tests; defaults hit the real store,
   files and HTTP endpoints. *)

(* Short-TTL cache for the git scans screens_of_env runs on every
   data refresh (diff files/lines/branches): the original reads
   reactive vcs stores computed off the render path, while a
   synchronous git diff + status + branch scan per dialog open
   blocked first paint for hundreds of ms. One second coalesces
   the startup refresh with the first dialog opens; explicit
   diff-source switches bypass the cache. *)
let git_cache_mutex = Mutex.create ()
let git_cache : (string, float * Obj.t) Hashtbl.t = Hashtbl.create 8

let git_cached key compute =
  let now = Unix.gettimeofday () in
  Mutex.lock git_cache_mutex;
  let hit =
    match Hashtbl.find_opt git_cache key with
    | Some (at, value) when now -. at < 1.0 -> Some value
    | _ -> None
  in
  Mutex.unlock git_cache_mutex;
  match hit with
  | Some value -> Obj.obj value
  | None ->
      let value = compute () in
      Mutex.lock git_cache_mutex;
      if Hashtbl.length git_cache >= 64 then Hashtbl.clear git_cache;
      Hashtbl.replace git_cache key (Unix.gettimeofday (), Obj.repr value);
      Mutex.unlock git_cache_mutex;
      value

(* ---------- DialogOpen ---------- *)

(* util/project.ts projectName over the stored project row:
   name, else canonical (worktree) basename. *)
type project_info = string -> (string option * string) option

let project_name_of ?project_info ~project_id ~directory () =
  match Option.bind project_info (fun lookup -> lookup project_id) with
  | Some (Some name, canonical) when name <> "" -> (Some name, Some canonical)
  | Some (None, canonical) ->
      ( Some
          (if canonical = "/" then Filename.basename directory
           else Filename.basename canonical),
        Some canonical )
  | Some (Some _, canonical) -> (Some (Filename.basename canonical), Some canonical)
  | None -> (Some (Filename.basename directory), Some directory)

let open_sessions_of_store ?(directory = Sys.getcwd ()) ?current_id
    ?(tabs = []) ?(attention = []) ?project_info store =
  Session_store.list store ~parent:Session_store.Root ~limit:50 ()
  |> List.map (fun (session : Session.t) ->
         let directory =
           if session.location.directory = "" then directory
           else session.location.directory
         in
         let project_name, project_canonical =
           project_name_of ?project_info ~project_id:session.projectID
             ~directory ()
         in
         {
           Tui_screens.session_id = session.id;
           title =
             Option.value session.title ~default:"Untitled session";
           directory;
           project_name;
           project_canonical;
           updated_ms = Int64.to_float session.time_updated;
           attention = List.mem session.id attention;
           running = Some session.id = current_id;
           in_tab = List.mem session.id tabs;
           parent_id = session.parentID;
           archived = false;
         })

(* project.sync(): the current project plus every distinct
   directory the recent sessions belong to; canonical dedupe and
   "/" exclusion happen in Tui_screens. *)
let open_projects_of ?project_info ~directory sessions =
  let dirs =
    directory
    :: List.map (fun (s : Tui_screens.open_session) -> s.directory) sessions
  in
  let seen = ref [] in
  dirs
  |> List.filter (fun dir ->
         if List.mem dir !seen then false
         else begin
           seen := dir :: !seen;
           true
         end)
  |> List.map (fun dir ->
         let project_id = Project_id.resolve dir in
         let name, canonical =
           match
             Option.bind project_info (fun lookup -> lookup project_id)
           with
           | Some (name, canonical) ->
               ( (match name with
                  | Some name when name <> "" -> Some name
                  | _ -> Some (Filename.basename canonical)),
                 canonical )
           | None -> (Some (Filename.basename dir), dir)
         in
         {
           Tui_screens.project_id = Some project_id;
           canonical;
           name;
           vcs_git = Sys.file_exists (Filename.concat canonical ".git");
         })

let open_matched_id_of_filter store filter =
  (* parseSessionID + session.get; only an exact id match counts *)
  let id = String.trim filter in
  if String.length id > 4 && String.sub id 0 4 = "ses_" then
    match Session_store.get store id with
    | Some session when session.id = id -> Some id
    | _ -> None
  else None

(* ---------- DialogPair ---------- *)

(* server.info urls + server.pair code/expires_in through the same
   handlers the HTTP server exposes; errors surface verbatim. *)
let pair_load_of ~urls ?(issue = fun () -> Server_gap.pair_issue Server_gap.default_state) () =
  let response = issue () in
  let body =
    match Json.parse response.Http_server.body with
    | Ok json -> json
    | Error _ -> Json.Null
  in
  let field name = Json.find name body in
  match (response.status, field "code", field "expires_in") with
  | 200, Some (Json.String code), Some (Json.Number raw) ->
      Tui_screens.Pair_loaded
        (Tui_screens.pair_info_of ~urls ~code
           ~expires_in:(int_of_float (float_of_string raw)))
  | _ ->
      let message =
        match field "message" with
        | Some (Json.String message) -> message
        | _ -> (
            match Json.find "error" body with
            | Some error -> (
                match Json.find "message" error with
                | Some (Json.String message) -> message
                | _ -> "Pairing is unavailable")
            | None -> "Pairing is unavailable")
      in
      Tui_screens.Pair_failed message

let server_urls ?hostname ~port () =
  Service.connection_urls
    (Printf.sprintf "http://%s:%d"
       (Option.value hostname ~default:"127.0.0.1") port)
    ?requested_hostname:hostname
    ~interfaces:(fun () -> []) ()

(* ---------- DialogUpdate ---------- *)

type update_check = {
  fetch : string -> (string, string) result;
  current : string;
  channel : string;
}

(* Update check fetch via Http_engine (sqrequest, curl fallback):
   -fsSL semantics = follow redirects, non-2xx is failure. The
   engine streams curl -i shape, so split the head off here. *)
let curl_fetch url =
  let curl_argv _config = [ "curl"; "-fsSL"; "--max-time"; "10"; url ] in
  match
    Http_engine.request ~method_:"GET" ~url ~headers:[] ~body:None
      ~redirects:20 ~curl_argv
      ~deadline:(Unix.gettimeofday () +. 10.0)
      ()
  with
  | Error _ -> Error "curl unavailable"
  | Ok collected -> (
      match collected.engine with
      | Sqrequest.Curl ->
          if collected.status = Unix.WEXITED 0 then Ok collected.raw
          else Error "update check failed"
      | Sqrequest.Sqrequest _ -> (
          match Http_engine.split_head collected.raw with
          | Some (status, _headers, body)
            when status >= 200 && status < 300 ->
              Ok body
          | _ -> Error "update check failed"))

(* updater release(): GET .../update/api/<channel>/cli/npm?current=
   returns {version, package?}; same version = current, newer =
   available, fetch/parse failure = check-failed wording. *)
let update_state_of_check check =
  (* services/updater.ts inspect: OPENCODE_DISABLE_AUTOUPDATE
     1/true skips the check entirely (no notification). *)
  if
    match Sys.getenv_opt "OPENCODE_DISABLE_AUTOUPDATE" with
    | Some value -> List.mem (String.lowercase_ascii value) [ "1"; "true" ]
    | None -> false
  then Tui_screens.Update_current
  else
  let url =
    Stats_debug.release_url ~channel:check.channel ~artifact:"cli"
      ~method_:None ~current:check.current ~brew_core:false
  in
  match check.fetch url with
  | Error message -> Tui_screens.Update_check_failed message
  | Ok body -> (
      match Json.parse body with
      | Ok json -> (
          match Json.find "version" json with
          | Some (Json.String latest) ->
              if
                Stats_debug.update_action ~current:check.current ~latest
                  Stats_debug.Policy_notify
                = Stats_debug.Action_notify
              then Tui_screens.Update_available_version latest
              else Tui_screens.Update_current
          | _ -> Tui_screens.Update_check_failed "Invalid update response")
      | Error _ -> Tui_screens.Update_check_failed "Invalid update response")

(* Updater check runs off the first frame (services/updater.ts
   inspect is async; the home slot appears when it lands). The
   first screens build spawns the fetch and reports current; a
   later refresh reads the landed state. *)
let update_cache : (string, Tui_screens.update_state) Hashtbl.t =
  Hashtbl.create 4

let update_cache_mutex = Mutex.create ()
let update_inflight : (string, unit) Hashtbl.t = Hashtbl.create 4

let update_state_async check =
  let key = check.channel ^ "\000" ^ check.current in
  Mutex.lock update_cache_mutex;
  let cached = Hashtbl.find_opt update_cache key in
  let spawn =
    cached = None && not (Hashtbl.mem update_inflight key)
  in
  if spawn then Hashtbl.replace update_inflight key ();
  Mutex.unlock update_cache_mutex;
  if spawn then
    ignore
      (Thread.create
         (fun () ->
           let state =
             try update_state_of_check check
             with _ -> Tui_screens.Update_current
           in
           Mutex.lock update_cache_mutex;
           Hashtbl.replace update_cache key state;
           Hashtbl.remove update_inflight key;
           Mutex.unlock update_cache_mutex)
         ());
  Option.value cached ~default:Tui_screens.Update_current

let update_pending () =
  Mutex.lock update_cache_mutex;
  let pending = Hashtbl.length update_inflight > 0 in
  Mutex.unlock update_cache_mutex;
  pending

(* ---------- DialogExperiments / TUI config ---------- *)

(* cli settings live in cli.json (v2); tui.json is only a
   one-time migration source when cli.json does not exist yet
   (load_config falls back to it). Reading tui.json directly
   ignored every setting the original had written to cli.json
   -- session.scrollbar included, so an enabled transcript
   scrollbar never rendered. *)
let tui_config_path (paths : Global_paths.t) =
  Filename.concat paths.config "cli.json"

let experiments_config_of config =
  match Tui_effects.get_path config [ "experimental" ] with
  | Some (Json.Object fields) ->
      List.filter_map
        (function
          | key, Json.Bool value -> Some (key, value) | _ -> None)
        fields
  | _ -> []

(* flagEnabled / flagState source: OPENCODE_FLAGS env wins, then
   config.experimental, then channel default (local/dev on). *)
let flag_source_env ?(getenv = Sys.getenv_opt) flag =
  match getenv "OPENCODE_FLAGS" with
  | None -> false
  | Some raw ->
      raw |> String.split_on_char ','
      |> List.exists (fun item ->
             let item = String.trim item in
             item = flag || item = "-" ^ flag || item = "all")

let flag_enabled_of ?getenv ~config ~channel flag =
  match getenv with
  | _ when flag_source_env ?getenv flag -> (
      match (match getenv with Some f -> f | None -> Sys.getenv_opt)
              "OPENCODE_FLAGS"
      with
      | Some raw ->
          let items =
            raw |> String.split_on_char ',' |> List.map String.trim
          in
          if List.mem ("-" ^ flag) items then false
          else List.mem flag items || List.mem "all" items
      | None -> false)
  | _ -> (
      match List.assoc_opt flag (experiments_config_of config) with
      | Some value -> value
      | None -> channel = "local" || channel = "dev")

(* config.update draft: experimental.<id> = next, persisted. *)
let save_experiment ~path config id next =
  let config =
    Tui_effects.set_path config [ "experimental"; id ] (Json.Bool next)
  in
  Tui_effects.mkdir_p (Filename.dirname path);
  let tmp = path ^ ".tmp" in
  let channel = open_out_bin tmp in
  Fun.protect
    ~finally:(fun () -> close_out_noerr channel)
    (fun () ->
      output_string channel (Json.to_string config);
      output_char channel '\n');
  Unix.rename tmp path;
  config

(* ---------- DialogStash ---------- *)

let max_stash_entries = 50

let stash_path (paths : Global_paths.t) =
  Filename.concat paths.state "prompt-stash.jsonl"

(* parsePromptStash: JSONL {prompt:{text,...}, timestamp}, invalid
   lines dropped, last 50 kept. Prompt text is the dialog surface. *)
let parse_stash text =
  text |> String.split_on_char '\n'
  |> List.filter (fun line -> String.trim line <> "")
  |> List.filter_map (fun line ->
         match Json.parse line with
         | Error _ -> None
         | Ok json -> (
             match (Json.find "prompt" json, Json.find "timestamp" json) with
             | Some prompt, Some (Json.Number raw) -> (
                 match Json.find "text" prompt with
                 | Some (Json.String text) ->
                     Some
                       {
                         Tui_screens.stash_id =
                           Printf.sprintf "stash-%s-%d" raw
                             (Hashtbl.hash text);
                         text;
                         timestamp_ms = float_of_string raw;
                       }
                 | _ -> None)
             | _ -> None))
  |> fun entries ->
  let count = List.length entries in
  if count <= max_stash_entries then entries
  else
    List.filteri (fun i _ -> i >= count - max_stash_entries) entries

let load_stash ~path =
  match Tui_effects.read_file path with
  | None -> []
  | Some text -> parse_stash text

let write_stash ~path entries =
  Tui_effects.mkdir_p (Filename.dirname path);
  let kept =
    let count = List.length entries in
    if count <= max_stash_entries then entries
    else List.filteri (fun i _ -> i >= count - max_stash_entries) entries
  in
  let tmp = path ^ ".tmp" in
  let channel = open_out_bin tmp in
  Fun.protect
    ~finally:(fun () -> close_out_noerr channel)
    (fun () ->
      List.iter
        (fun (entry : Tui_screens.stash_entry) ->
          let json =
            Json.Object
              [
                ( "prompt",
                  Json.Object [ ("text", Json.String entry.text) ] );
                ( "timestamp",
                  Json.Number
                    (Printf.sprintf "%.0f" entry.timestamp_ms) );
              ]
          in
          output_string channel (Json.to_string json);
          output_char channel '\n')
        kept);
  Unix.rename tmp path;
  kept

(* push/pop/remove re-read the file first (never write a cached
   list back), exactly like prompt/stash.tsx update(). *)
let stash_push ~path ~now_ms text =
  let entries = load_stash ~path in
  write_stash ~path
    (entries
    @ [
        {
          Tui_screens.stash_id =
            Printf.sprintf "stash-%.0f-%d" now_ms (Hashtbl.hash text);
          text;
          timestamp_ms = now_ms;
        };
      ])

let stash_remove ~path stash_id =
  let entries = load_stash ~path in
  write_stash ~path
    (List.filter
       (fun (entry : Tui_screens.stash_entry) -> entry.stash_id <> stash_id)
       entries)

(* ---------- DialogShellOutput polling ---------- *)

let shell_page_bytes = 64 * 1024
let shell_poll_interval_ms = 1000

type shell_poll = {
  cursor : int option;
  output : string;
  omitted : bool;
  missing : bool;
  error : string option;
}

let shell_poll_init =
  { cursor = None; output = ""; omitted = false; missing = false; error = None }

type shell_page = { page_output : string; page_cursor : int; page_size : int }

(* load(): first read seeks to size-PAGE_BYTES (omitted when >0),
   then appends pages, tail-capped at PAGE_BYTES. Returns the next
   poll state and whether more data is immediately available. *)
let shell_poll_step poll ~head_size page =
  let cursor, omitted =
    match poll.cursor with
    | Some cursor -> (cursor, poll.omitted)
    | None ->
        let start = max 0 (head_size - shell_page_bytes) in
        (start, start > 0)
  in
  let advanced = page.page_cursor > cursor in
  let joined = poll.output ^ page.page_output in
  let omitted = omitted || String.length joined > shell_page_bytes in
  let output =
    if String.length joined > shell_page_bytes then
      String.sub joined
        (String.length joined - shell_page_bytes)
        shell_page_bytes
    else joined
  in
  ( {
      cursor = Some page.page_cursor;
      output;
      omitted;
      missing = false;
      error = None;
    },
    advanced && page.page_cursor < page.page_size )

let shell_poll_error poll ~not_found =
  {
    poll with
    missing = not_found;
    error =
      Some
        (if not_found then "Shell output is no longer available."
         else "Unable to read shell output. Retrying…");
  }

let shell_view_of ~command ~status poll =
  {
    Tui_screens.shell_command = command;
    shell_status = status;
    shell_output = (if poll.output = "" then None else Some poll.output);
    shell_omitted = poll.omitted;
    shell_error = poll.error;
  }

(* ---------- DialogUsage ---------- *)

(* usage.limits: null = not signed in to Console; an object with
   workspace/go/limits = loaded. Model rows come from the limits
   entries (name + footer), Go windows first. *)
let usage_state_of_json = function
  | Json.Null -> Tui_effects.Usage_signed_out
  | Json.Object _ as json ->
      let workspace =
        match Json.find "workspace" json with
        | Some workspace -> (
            match Json.find "name" workspace with
            | Some (Json.String name) -> Some name
            | _ -> None)
        | None -> None
      in
      let go =
        match Json.find "go" json with
        | Some (Json.Object windows) ->
            windows
            |> List.filter_map (fun (window, meter) ->
                   match
                     ( Json.find "percent" meter,
                       Json.find "resetsAt" meter )
                   with
                   | Some (Json.Number percent), resets ->
                       let title =
                         match window with
                         | "fiveHour" -> "5-hour limit"
                         | "weekly" -> "Weekly limit"
                         | "monthly" -> "Monthly limit"
                         | other -> other
                       in
                       let description =
                         match resets with
                         | Some (Json.Number raw) ->
                             "resets " ^ raw
                         | _ -> ""
                       in
                       Some
                         ( title,
                           description,
                           Printf.sprintf "%d%% used"
                             (int_of_float
                                (Float.round (float_of_string percent))) )
                   | _ -> None)
        | _ -> []
      in
      let rows =
        match Json.find "limits" json with
        | Some (Json.Array entries) ->
            entries
            |> List.filter_map (fun entry ->
                   match Json.find "name" entry with
                   | Some (Json.String name) ->
                       let footer =
                         match Json.find "left" entry with
                         | Some (Json.Number raw) ->
                             Some
                               (Printf.sprintf "$%.2f left"
                                  (float_of_string raw))
                         | _ -> None
                       in
                       Some (name, footer)
                   | _ -> None)
            |> List.sort (fun (a, _) (b, _) -> String.compare a b)
        | _ -> []
      in
      Tui_effects.Usage_limits { workspace; resets = None; go; rows }
  | _ -> Tui_effects.Usage_loading

(* Signed-in check mirrors usage.tsx: no Console credential means
   limits resolve to null without a request. *)
let usage_lines_of ~signed_in ~fetch_limits ~tokens ~cost ~model_name =
  if not signed_in then Tui_effects.usage_lines Tui_effects.Usage_signed_out
  else
    match fetch_limits () with
    | None ->
        Tui_effects.usage_lines_of_session ~tokens ~cost ~model_name
    | Some json -> Tui_effects.usage_lines (usage_state_of_json json)


(* Structured DialogUsage view from the same limits JSON: Go
   windows (limited -> error footer) then model rows sorted by
   name (footer "$X left" selected-only, error at out/reached). *)
let usage_view_of_json = function
  | Json.Null -> Tui_dialogs.Usage_signed_out_view
  | Json.Object _ as json ->
      let workspace =
        match Json.find "workspace" json with
        | Some workspace -> (
            match Json.find "name" workspace with
            | Some (Json.String name) -> Some name
            | _ -> None)
        | None -> None
      in
      let go =
        match Json.find "go" json with
        | Some (Json.Object windows) ->
            [ ("fiveHour", "5-hour"); ("weekly", "Weekly"); ("monthly", "Monthly") ]
            |> List.filter_map (fun (window, title) ->
                   match Json.find window (Json.Object windows) with
                   | Some meter -> (
                       match Json.find "percent" meter with
                       | Some (Json.Number percent) ->
                           let description =
                             match Json.find "resetsAt" meter with
                             | Some (Json.Number raw) -> Some ("resets " ^ raw)
                             | Some (Json.String raw) -> Some ("resets " ^ raw)
                             | _ -> None
                           in
                           let danger =
                             Json.find "limited" meter = Some (Json.Bool true)
                           in
                           Some
                             (Tui_dialogs.usage_row
                                ~value:("go:" ^ window) ~title
                                ~category:"OpenCode Go" ?description
                                ~footer:
                                  (Printf.sprintf "%d%% used"
                                     (int_of_float
                                        (Float.round
                                           (float_of_string percent))))
                                ~footer_danger:danger ())
                       | _ -> None)
                   | None -> None)
        | _ -> []
      in
      let rows =
        match Json.find "limits" json with
        | Some (Json.Array entries) ->
            entries
            |> List.filter_map (fun entry ->
                   match Json.find "name" entry with
                   | Some (Json.String name) ->
                       let value =
                         match
                           ( Json.find "providerID" entry,
                             Json.find "id" entry )
                         with
                         | Some (Json.String provider), Some (Json.String id) ->
                             provider ^ "/" ^ id
                         | _ -> name
                       in
                       let footer =
                         match Json.find "left" entry with
                         | Some (Json.Number raw) ->
                             Some
                               (Printf.sprintf "$%.2f left"
                                  (float_of_string raw))
                         | _ -> None
                       in
                       let danger =
                         match Json.find "level" entry with
                         | Some (Json.String ("out" | "reached")) -> true
                         | _ ->
                             Json.find "reached" entry
                             = Some (Json.Bool true)
                       in
                       Some
                         (Tui_dialogs.usage_row ~value ~title:name
                            ?category:
                              (if go <> [] then Some "Console limits"
                               else None)
                            ?footer ~footer_danger:danger
                            ~footer_selected_only:true ())
                   | _ -> None)
            |> List.sort (fun a b ->
                   String.compare a.Tui_dialogs.usage_title
                     b.Tui_dialogs.usage_title)
        | _ -> []
      in
      let description =
        [ Option.map (fun name -> "Workspace: " ^ name) workspace ]
        |> List.filter_map Fun.id |> String.concat " \u{00b7} "
      in
      Tui_dialogs.Usage_limits_view { description; rows = go @ rows }
  | _ -> Tui_dialogs.Usage_loading_view

let usage_view_of ~signed_in ~fetch_limits ~tokens ~cost ~model_name =
  if not signed_in then Tui_dialogs.Usage_signed_out_view
  else
    match fetch_limits () with
    | None ->
        Tui_dialogs.Usage_lines_view
          (Tui_effects.usage_lines_of_session ~tokens ~cost ~model_name)
    | Some json -> usage_view_of_json json

(* ---------- assembled screens snapshot ---------- *)

type env = {
  paths : Global_paths.t;
  directory : string;
  version : string;
  channel : string;
  store : Session_store.t;
  (* Shared session-deep state (attach_db'd): fork/revert go
     through it, never a throwaway. *)
  deep : Session_deep.state option;
  current_session_id : string option;
  server_urls : string list;
  signed_in : bool;
  fetch_limits : unit -> Json.t option;
  project_info : project_info option;
  fetch_update : string -> (string, string) result;
  model_name : string option;
  tokens : int option;
  cost : float;
}

(* ---------- feature-plugin panels (diff/stats) ---------- *)

(* diff-viewer.tsx default source "branch": file rows against the
   merge base with the default branch (origin/HEAD), falling back
   to HEAD when no remote default exists; untracked files list as
   added. Rows only (file/status/+/-), no patch bodies. *)
let diff_lines_of ~directory =
  let git args = Worktree.git_run ~cwd:directory args in
  let code, _, _ = git [ "rev-parse"; "--git-dir" ] in
  if code <> 0 then []
  else
    let trim = Http_server.trim in
    let base =
      let code, stdout, _ =
        git [ "symbolic-ref"; "--short"; "refs/remotes/origin/HEAD" ]
      in
      if code = 0 && trim stdout <> "" then
        let code, stdout, _ =
          git [ "merge-base"; trim stdout; "HEAD" ]
        in
        if code = 0 && trim stdout <> "" then trim stdout else "HEAD"
      else "HEAD"
    in
    let has_head =
      let code, _, _ = git [ "rev-parse"; "--verify"; "HEAD" ] in
      code = 0
    in
    let ref_ =
      if has_head then base
      else "4b825dc642cb6eb9a060e54bf8d69288fbee4904"
    in
    let _, name_status, _ =
      git
        [
          "diff"; "--no-ext-diff"; "--no-renames"; "--name-status"; "-z";
          ref_; "--"; ".";
        ]
    in
    let _, numstat, _ =
      git
        [
          "diff"; "--no-ext-diff"; "--no-renames"; "--numstat"; "-z";
          ref_; "--"; ".";
        ]
    in
    let nuls text =
      String.split_on_char '\000' text
      |> List.filter (fun part -> part <> "")
    in
    let rec pairs acc = function
      | code :: file :: rest -> pairs ((file, code) :: acc) rest
      | _ -> List.rev acc
    in
    let items = pairs [] (nuls name_status) in
    let stats =
      nuls numstat
      |> List.filter_map (fun row ->
             match String.split_on_char '\t' row with
             | additions :: deletions :: file :: _ ->
                 Some
                   ( file,
                     ( int_of_string_opt additions
                       |> Option.value ~default:0,
                       int_of_string_opt deletions
                       |> Option.value ~default:0 ) )
             | _ -> None)
    in
    let _, porcelain, _ =
      git
        [
          "status"; "--porcelain=v1"; "--untracked-files=all";
          "--no-renames"; "-z"; "--"; ".";
        ]
    in
    let untracked =
      nuls porcelain
      |> List.filter_map (fun item ->
             if
               String.length item >= 4
               && String.sub item 0 2 = "??"
             then
               let file = String.sub item 3 (String.length item - 3) in
               if List.mem_assoc file items then None
               else Some (file, "A")
             else None)
    in
    (items @ untracked)
    |> List.sort (fun (a, _) (b, _) -> String.compare a b)
    |> List.map (fun (file, code) ->
           let status =
             if code = "" then "M" else String.sub code 0 1
           in
           let additions, deletions =
             Option.value (List.assoc_opt file stats) ~default:(0, 0)
           in
           Printf.sprintf "%s %s +%d -%d" status file additions
             deletions)

(* stats.tsx poster metrics (stats-data.ts): tokens compact,
   best streak, active days, sessions, over the whole store. *)
let stats_number value =
  let format scaled suffix =
    let text = Printf.sprintf "%.1f" scaled in
    let text =
      if
        String.length text >= 2
        && String.sub text (String.length text - 2) 2 = ".0"
      then String.sub text 0 (String.length text - 2)
      else text
    in
    text ^ suffix
  in
  if value < 1000. then Printf.sprintf "%.0f" value
  else if value < 1_000_000. then format (value /. 1000.) "K"
  else if value < 1_000_000_000. then format (value /. 1_000_000.) "M"
  else if value < 1_000_000_000_000. then
    format (value /. 1_000_000_000.) "B"
  else format (value /. 1_000_000_000_000.) "T"

let stats_lines_of store =
  let sessions = Session_store.list store ~limit:100000 () in
  let tokens = ref 0. in
  let days = Hashtbl.create 64 in
  List.iter
    (fun (listed : Session.t) ->
      (* listed may be metadata; scan history uncached, one
         session at a time, without pinning it in the store *)
      let session =
        Option.value
          (Session_store.load_uncached store listed.Session.id)
          ~default:listed
      in
      List.iter
        (function
          | Message.Assistant message ->
              (match message.tokens with
               | Some t ->
                   tokens :=
                     !tokens +. t.Message.input +. t.output
                     +. t.reasoning +. t.cache_read +. t.cache_write
               | None -> ());
              let day =
                Int64.to_float message.base.time_created
                /. 86_400_000.
                |> int_of_float
              in
              Hashtbl.replace days day ()
          | _ -> ())
        (Session.history session))
    sessions;
  if sessions = [] then []
  else
    let sorted_days =
      Hashtbl.fold (fun day () acc -> day :: acc) days []
      |> List.sort compare
    in
    let best_streak =
      let rec go best current = function
        | [] -> max best current
        | [ _ ] -> max best current
        | a :: (b :: _ as rest) ->
            if b = a + 1 then go best (current + 1) rest
            else go (max best current) 1 rest
      in
      match sorted_days with [] -> 0 | _ -> go 1 1 sorted_days
    in
    [
      "TOKENS " ^ stats_number !tokens;
      Printf.sprintf "best streak %d" best_streak;
      Printf.sprintf "active days %d" (List.length sorted_days);
      Printf.sprintf "sessions %d" (List.length sessions);
    ]

(* diff-viewer working source: git diff HEAD in the session
   directory (vcs.diff mode working, context 12). Empty outside
   a repository. *)
let diff_files_of_directory directory =
  let command =
    Printf.sprintf
      "git -C %s diff --no-color -U12 HEAD 2>/dev/null"
      (Filename.quote directory)
  in
  match Unix.open_process_in command with
  | exception _ -> []
  | channel ->
      let buffer = Buffer.create 8192 in
      (try
         while true do
           Buffer.add_channel buffer channel 8192
         done
       with End_of_file -> ());
      ignore (Unix.close_process_in channel);
      Tui_feature.parse_patch (Buffer.contents buffer)

(* diff-viewer sources (diff-viewer.tsx + vcs.diff modes):
   working = vs HEAD, branch = merge-base(default branch, HEAD)
   vs working tree, committed = merge-base vs HEAD, turn =
   session.diff (files the latest turn touched, vs HEAD).
   Returns files + source detail ("vs <base>" / "vs HEAD" /
   "Base not reported" when no base resolves). *)
let git_text_of directory args =
  let code, stdout, _ = Worktree.git_run ~cwd:directory args in
  (code, String.trim stdout)

let diff_base_of directory =
  let candidates =
    let code, ref_ =
      git_text_of directory
        [ "symbolic-ref"; "--short"; "refs/remotes/origin/HEAD" ]
    in
    (if code = 0 && ref_ <> "" then [ ref_ ] else [])
    @ [ "origin/main"; "origin/master"; "main"; "master" ]
  in
  let current =
    match git_text_of directory [ "branch"; "--show-current" ] with
    | 0, name when name <> "" -> Some name
    | _ -> None
  in
  List.find_map
    (fun candidate ->
      let name =
        match String.index_opt candidate '/' with
        | Some i when String.sub candidate 0 i = "origin" ->
            String.sub candidate (i + 1) (String.length candidate - i - 1)
        | _ -> candidate
      in
      if current = Some name && candidate = name then None
      else
        match
          git_text_of directory
            [ "rev-parse"; "--verify"; "--quiet"; candidate ^ "^{commit}" ]
        with
        | 0, _ -> (
            match git_text_of directory [ "merge-base"; candidate; "HEAD" ] with
            | 0, merge_base when merge_base <> "" ->
                Some (name, merge_base)
            | _ -> None)
        | _ -> None)
    candidates

(* DiffBaseDialog branch list (vcs.branch.list, plugin/vcs/git.ts
   branches): local and remote names with the refs/heads|remotes
   namespace stripped, symbolic refs (remote HEAD) excluded,
   newest committerdate first, search is a trimmed case-insensitive
   substring and the limit applies after filtering. *)
let diff_branches_search directory ~search ~limit =
  let search = String.lowercase_ascii (String.trim search) in
  let code, stdout, _ =
    Worktree.git_run ~cwd:directory
      [
        "for-each-ref";
        "--sort=refname";
        "--sort=-committerdate";
        "--format=%(refname:lstrip=2)%00%(symref)";
        "refs/heads";
        "refs/remotes";
      ]
  in
  if code <> 0 then []
  else
    let contains haystack needle =
      let h = String.length haystack and n = String.length needle in
      let rec go i =
        i + n <= h && (String.sub haystack i n = needle || go (i + 1))
      in
      n = 0 || go 0
    in
    String.split_on_char '\n' stdout
    |> List.filter_map (fun line ->
           match String.index_opt line '\000' with
           | None -> None
           | Some sep ->
               let name = String.sub line 0 sep in
               let symref =
                 String.sub line (sep + 1) (String.length line - sep - 1)
               in
               if name = "" || symref <> "" then None
               else if
                 search <> ""
                 && not (contains (String.lowercase_ascii name) search)
               then None
               else Some name)
    |> List.filteri (fun i _ -> i < limit)

let diff_branches_of directory =
  diff_branches_search directory ~search:"" ~limit:100

(* vcs.branch.list failure surface for DiffBaseDialog: a non-git
   directory (or git failure) is an error, not an empty list *)
let diff_branches_search_result directory ~search ~limit =
  let code, _, stderr =
    Worktree.git_run ~cwd:directory [ "rev-parse"; "--git-dir" ]
  in
  if code <> 0 then
    Error (if String.trim stderr = "" then "not a git repository" else String.trim stderr)
  else Ok (diff_branches_search directory ~search ~limit)

(* Untracked files are diffed whole (--unified=1000000) and the
   patch is kept in the sidebar/diff state, then re-made on every
   refresh: an 8 MB untracked log cost ~2x its size resident plus
   the same again in garbage per turn. Past this size only the
   header is kept and additions are counted by streaming the file
   (the original renders such a diff, but a 1 MB+ added file is
   not readable in a terminal pane anyway). Low-memory mode: 256 KB. *)
let untracked_patch_cap () =
  Gc_policy.by_tier ~full:(1024 * 1024) ~t128:(256 * 1024) ~t64:(128 * 1024)
    ~t32:(64 * 1024) ()

let untracked_too_large ~directory file =
  let path =
    if Filename.is_relative file then Filename.concat directory file else file
  in
  match Unix.LargeFile.stat path with
  | { Unix.LargeFile.st_kind = Unix.S_REG; st_size; _ }
    when Int64.compare st_size (Int64.of_int (untracked_patch_cap ())) > 0 -> (
      try
        let fd = Unix.openfile path [ Unix.O_RDONLY; Unix.O_CLOEXEC ] 0 in
        Fun.protect
          ~finally:(fun () -> Unix.close fd)
          (fun () ->
            let chunk = Bytes.create 65536 in
            let rec loop lines last =
              match Unix.read fd chunk 0 (Bytes.length chunk) with
              | 0 -> if last <> '\n' && last <> '\000' then lines + 1 else lines
              | n ->
                  let lines = ref lines in
                  for i = 0 to n - 1 do
                    if Bytes.unsafe_get chunk i = '\n' then incr lines
                  done;
                  loop !lines (Bytes.get chunk (n - 1))
            in
            Some (loop 0 '\000'))
      with _ -> None)
  | _ -> None
  | exception _ -> None

let diff_files_of_source ~directory ~mode ?(turn_files = []) ?base () =
  (* diff resource error: outside a repository the vcs.diff /
     session.diff load fails, it is not an empty diff *)
  let git_code, _, _ =
    Worktree.git_run ~cwd:directory [ "rev-parse"; "--git-dir" ]
  in
  if git_code <> 0 then
    ( [],
      Some
        (if mode = "turn" then "Diff unavailable"
         else "Base or diff unavailable") )
  else
  let patch args =
    let _, stdout, _ = Worktree.git_run ~cwd:directory args in
    Tui_feature.parse_patch stdout
  in
  let untracked_patch files =
    (* untracked files as added patches (vcs.diff untracked) *)
    let _, porcelain, _ =
      Worktree.git_run ~cwd:directory
        [
          "status"; "--porcelain=v1"; "--untracked-files=all";
          "--no-renames"; "-z"; "--"; ".";
        ]
    in
    String.split_on_char '\000' porcelain
    |> List.filter_map (fun item ->
           if String.length item >= 4 && String.sub item 0 2 = "??" then
             let file = String.sub item 3 (String.length item - 3) in
             if
               List.exists
                 (fun (f : Tui_feature.diff_file) -> f.file = file)
                 files
             then None
             else
               match untracked_too_large ~directory file with
               | Some additions ->
                   (* past the cap: count lines from the file, keep
                      only the header (see untracked_patch_cap) *)
                   Some
                     {
                       Tui_feature.file;
                       patch =
                         Printf.sprintf
                           "diff --git a/%s b/%s\nnew file mode 100644\n\
                            --- /dev/null\n+++ b/%s\n"
                           file file file;
                       additions;
                       deletions = 0;
                       status = "added";
                     }
               | None ->
               (* vcs.diff untracked: git diff --no-index vs /dev/null,
                  so mode/binary/no-newline match the original *)
               let _, patch_text, _ =
                 Worktree.git_run ~cwd:directory
                   [
                     "diff"; "--no-index"; "--patch"; "--no-ext-diff";
                     "--no-renames"; "--unified=1000000"; "--"; "/dev/null";
                     file;
                   ]
               in
               if patch_text = "" then None
               else
                 let additions =
                   String.split_on_char '\n' patch_text
                   |> List.fold_left
                        (fun acc line ->
                          if
                            String.length line > 0 && line.[0] = '+'
                            && not
                                 (String.length line >= 3
                                 && String.sub line 0 3 = "+++")
                          then acc + 1
                          else acc)
                        0
                 in
                 Some
                   {
                     Tui_feature.file;
                     patch = patch_text;
                     additions;
                     deletions = 0;
                     status = "added";
                   }
           else None)
  in
  match mode with
  | "working" ->
      let files = patch [ "diff"; "--no-color"; "-U12"; "HEAD" ] in
      (files @ untracked_patch files, Some "vs HEAD")
  | "committed" -> (
      match
        (match base with
         | Some ref_ -> (
             match git_text_of directory [ "merge-base"; ref_; "HEAD" ] with
             | 0, merge_base when merge_base <> "" -> Some (ref_, merge_base)
             | _ -> None)
         | None -> diff_base_of directory)
      with
      | Some (name, merge_base) ->
          ( patch
              [ "diff"; "--no-color"; "-U12"; merge_base; "HEAD" ],
            Some ("vs " ^ name) )
      | None -> ([], Some "Base not reported"))
  | "turn" ->
      let files =
        if turn_files = [] then []
        else
          patch
            ([ "diff"; "--no-color"; "-U12"; "HEAD"; "--" ]
            @ List.map (fun f -> ":(literal)" ^ f) turn_files)
      in
      let untracked =
        untracked_patch files
        |> List.filter (fun (f : Tui_feature.diff_file) ->
               List.mem f.file turn_files)
      in
      (files @ untracked, None)
  | _ -> (
      (* branch (default): merge-base vs working tree + untracked *)
      match
        (match base with
         | Some ref_ -> (
             match git_text_of directory [ "merge-base"; ref_; "HEAD" ] with
             | 0, merge_base when merge_base <> "" -> Some (ref_, merge_base)
             | _ -> None)
         | None -> diff_base_of directory)
      with
      | Some (name, merge_base) ->
          let files = patch [ "diff"; "--no-color"; "-U12"; merge_base ] in
          (files @ untracked_patch files, Some ("vs " ^ name))
      | None ->
          let files = patch [ "diff"; "--no-color"; "-U12"; "HEAD" ] in
          (files @ untracked_patch files, Some "Base not reported"))

(* session.diff turn files: paths edit/write/patch tools touched
   in the latest assistant turn (after the last user message),
   relative to the session directory. *)
let turn_files_of_messages ~directory messages =
  let rec last_turn acc = function
    | [] -> acc
    | Message.User _ :: rest -> last_turn [] rest
    | Message.Assistant { content; _ } :: rest ->
        let files =
          List.concat_map
            (function
              | Message.Tool { name; state; _ }
                when List.mem name [ "edit"; "write"; "patch"; "apply_patch" ] ->
                  let input =
                    match state with
                    | Message.Running { input; _ }
                    | Message.Completed { input; _ }
                    | Message.Error { input; _ } ->
                        input
                    | Message.Streaming _ -> []
                  in
                  List.filter_map
                    (fun key ->
                      match List.assoc_opt key input with
                      | Some (Message.String path) -> Some path
                      | _ -> None)
                    [ "filePath"; "path"; "file" ]
              | _ -> [])
            content
        in
        last_turn (acc @ files) rest
    | _ :: rest -> last_turn acc rest
  in
  last_turn [] messages
  |> List.map (fun path ->
         if Filename.is_relative path then path
         else
           let prefix = directory ^ "/" in
           if
             String.length path > String.length prefix
             && String.sub path 0 (String.length prefix) = prefix
           then
             String.sub path (String.length prefix)
               (String.length path - String.length prefix)
           else path)
  |> List.sort_uniq String.compare

(* stats page: experimental.session.stats from Jan 1 local,
   tools none. *)
let stats_input_of_store store =
  let now = Unix.localtime (Unix.gettimeofday ()) in
  let jan1 =
    Unix.mktime
      {
        now with
        Unix.tm_mon = 0;
        tm_mday = 1;
        tm_hour = 0;
        tm_min = 0;
        tm_sec = 0;
      }
  in
  let from_ms = fst jan1 *. 1000. in
  let to_ms = Unix.gettimeofday () *. 1000. in
  Tui_feature.stats_of_sessions
    ~load_history:(fun (listed : Session.t) ->
      Session_store.load_uncached store listed.Session.id)
    ~from_ms ~to_ms
    (Session_store.list store ~limit:100000 ())

(* config/index.tsx leader.timeout / v1 leader_timeout:
   Schema.Int > 0, default 2000; invalid values fall back *)
let leader_timeout_of_config config =
  let valid = function
    | Some (Json.Number n) -> (
        match int_of_string_opt n with
        | Some value when value > 0 -> Some value
        | _ -> None)
    | _ -> None
  in
  match
    ( valid (Tui_effects.get_path config [ "leader"; "timeout" ]),
      valid (Tui_effects.get_path config [ "leader_timeout" ]) )
  with
  | Some value, _ | _, Some value -> value
  | None, None -> 2000

let screens_of_env ?(plugin_lines = []) ?(plugin_infos = [])
    ?(terminal_lines = []) ?(light = false) env =
  let config = Tui_effects.load_config (tui_config_path env.paths) in
  let sessions =
    open_sessions_of_store ~directory:env.directory
      ?project_info:env.project_info
      ?current_id:env.current_session_id
      ~tabs:
        (match env.current_session_id with
         | Some id -> [ id ]
         | None -> [])
      env.store
  in
  (* light = first frame: diff/stats git+store scans land with
     the startup refresh, like the original reactive stores *)
  let timed label f =
    let started = Unix.gettimeofday () in
    let result = f () in
    Tui_util.timing_log label started;
    result
  in
  let diff_files, diff_source_detail =
    if light then ([], None)
    else
      timed "screens.diff_files" (fun () ->
          git_cached ("diff_files:" ^ env.directory) (fun () ->
              diff_files_of_source ~directory:env.directory
                ~mode:"branch" ()))
  in
  let diff_lines =
    if light then []
    else
      timed "screens.diff_lines" (fun () ->
          git_cached ("diff_lines:" ^ env.directory) (fun () ->
              diff_lines_of ~directory:env.directory))
  in
  let stats_lines =
    if light then [] else timed "screens.stats_lines" (fun () -> stats_lines_of env.store)
  in
  let stats_input =
    if light then None
    else timed "screens.stats_input" (fun () -> Some (stats_input_of_store env.store))
  in
  let diff_branches =
    if light then []
    else
      timed "screens.diff_branches" (fun () ->
          git_cached ("diff_branches:" ^ env.directory) (fun () ->
              diff_branches_of env.directory))
  in
  let open_projects =
    open_projects_of ?project_info:env.project_info ~directory:env.directory
      sessions
  in
  {
    Tui_screens.default_data with
    home = env.paths.home;
    open_sessions = sessions;
    open_projects;
    open_worktrees =
      (if light then []
       else
         open_projects
         |> List.filter_map (fun (project : Tui_screens.open_project) ->
                match project.project_id with
                | Some id when project.vcs_git ->
                    let directories =
                      git_cached ("worktrees:" ^ project.canonical)
                        (fun () ->
                          let code, stdout, _ =
                            Worktree.git_run ~cwd:project.canonical
                              [ "worktree"; "list"; "--porcelain" ]
                          in
                          if code <> 0 then []
                          else
                            String.split_on_char '\n' stdout
                            |> List.filter_map (fun line ->
                                   if
                                     String.length line > 9
                                     && String.sub line 0 9 = "worktree "
                                   then
                                     Some
                                       (String.trim
                                          (String.sub line 9
                                             (String.length line - 9)))
                                   else None))
                    in
                    Some (id, directories)
                | _ -> None));
    workspace_current_directory = Some env.directory;
    workspace_project_id = Project_id.resolve env.directory;
    highlights_version = env.version;
    pair_load = pair_load_of ~urls:env.server_urls ();
    update_state =
      update_state_async
        {
          fetch = env.fetch_update;
          current = env.version;
          channel = env.channel;
        };
    experiments_config = experiments_config_of config;
    session_scrollbar =
      (match Tui_effects.get_path config [ "session"; "scrollbar" ] with
       | Some (Json.Bool value) -> value
       | _ -> false);
    mouse_enabled =
      (match Tui_effects.get_path config [ "mouse" ] with
       | Some (Json.Bool value) -> value
       | _ -> true);
    session_thinking_show =
      (match Tui_effects.get_path config [ "session"; "thinking" ] with
       | Some (Json.String "show") -> true
       | _ -> false);
    session_grouping_auto =
      (match Tui_effects.get_path config [ "session"; "grouping" ] with
       | Some (Json.String "none") -> false
       | _ -> true);
    session_verbosity =
      (match Tui_effects.get_path config [ "session"; "verbosity" ] with
       | Some (Json.String ("low" | "medium" | "high" as value)) -> value
       | _ -> "low");
    session_markdown_source =
      (match Tui_effects.get_path config [ "session"; "markdown" ] with
       | Some (Json.String "source") -> true
       | _ -> false);
    session_tps =
      (match Tui_effects.get_path config [ "session"; "tps" ] with
       | Some (Json.Bool value) -> value
       | _ -> true);
    experiments_flag_enabled =
      flag_enabled_of ~config ~channel:env.channel;
    experiments_flag_source_env = flag_source_env;
    stash_entries = load_stash ~path:(stash_path env.paths);
    diff_lines;
    plugin_lines;
    stats_lines;
    terminal_lines;
    diff_files;
    diff_source = "branch";
    diff_source_detail;
    diff_loading = light;
    plugin_entries =
      (let targets_of json =
         match Json.find "plugins" json with
         | Some (Json.Array entries) ->
             List.filter_map
               (function
                 | Json.String target -> Some target
                 | Json.Object fields -> (
                     match List.assoc_opt "package" fields with
                     | Some (Json.String target) -> Some target
                     | _ -> None)
                 | _ -> None)
               entries
         | _ -> []
       in
       let targets =
         match Sys.getenv_opt "OPENCODE_CLI_CONFIG_CONTENT" with
         | Some text when text <> "" -> (
             match Json.parse text with
             | Ok json when Json.find "plugins" json <> None ->
                 targets_of json
             | _ -> targets_of config)
         | _ -> targets_of config
       in
       let enabled id = Plugin.tui_enabled_of_targets targets id in
       Tui_feature.sort_plugin_entries
         (Tui_feature.builtin_plugin_entries
            ~active:
              (List.filter enabled Tui_feature.builtin_tui_plugins)
          @ List.map
              (fun (entry : Tui_feature.plugin_entry) ->
                match entry.id with
                | Some id
                  when entry.runtime = `Tui && entry.status = "active"
                       && not (enabled id) ->
                    { entry with status = "inactive" }
                | _ -> entry)
              (Tui_feature.plugin_entries_of_infos plugin_infos)));
    stats_input;
    keybinds = Tui_keybind.resolve config;
    leader_timeout_ms = leader_timeout_of_config config;
    cursor_style =
      (match Tui_effects.get_path config [ "cursor"; "style" ] with
       | Some (Json.String ("block" | "underline" | "line" | "default" as style)) ->
           style
       | _ -> "block");
    cursor_blinking =
      (match Tui_effects.get_path config [ "cursor"; "blinking" ] with
       | Some (Json.Bool value) -> value
       | _ -> true);
    diff_branches;
    diff_branch_search =
      (fun search ->
        diff_branches_search_result env.directory ~search ~limit:100);
  }

let usage_lines_of_env env =
  usage_lines_of ~signed_in:env.signed_in ~fetch_limits:env.fetch_limits
    ~tokens:env.tokens ~cost:env.cost ~model_name:env.model_name

let usage_view_of_env env =
  usage_view_of ~signed_in:env.signed_in ~fetch_limits:env.fetch_limits
    ~tokens:env.tokens ~cost:env.cost ~model_name:env.model_name

let settings_stored_of_env env =
  let config = Tui_effects.load_config (tui_config_path env.paths) in
  Tui_effects.stored_lookup config
